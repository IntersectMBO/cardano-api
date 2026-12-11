{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Api.IO
  ( tests
  )
where

import Cardano.Api

import Control.Exception (bracket, finally)
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory
  ( createDirectory
  , createFileLink
  , getPermissions
  , pathIsSymbolicLink
  , removeFile
  , setOwnerWritable
  , setPermissions
  )
import System.FilePath ((</>))
import System.IO
  ( BufferMode (..)
  , IOMode (..)
  , hClose
  , hGetBuffering
  , hSetBuffering
  , stdout
  , withFile
  )
import System.IO.Error (doesNotExistErrorType, ioeSetErrorString, mkIOError)

import Test.Cardano.Api.IO.Compat (makeGroupOtherReadable, readPipeWrittenThrough)

import Hedgehog
import Hedgehog.Extras qualified as H
import Hedgehog.Extras.Stock.OS (isWin32)
import Hedgehog.Internal.Property
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog

prop_fileIOErrorMatchingFilename :: Property
prop_fileIOErrorMatchingFilename = H.propertyOnce $ do
  let ioe =
        ioeSetErrorString
          (mkIOError doesNotExistErrorType "withBinaryFile" Nothing (Just "p"))
          "missing file"
  displayError (FileIOError "p" ioe :: FileError ())
    === "p: withBinaryFile: does not exist (missing file)"

prop_fileIOErrorWithoutFilename :: Property
prop_fileIOErrorWithoutFilename = H.propertyOnce $ do
  let ioe =
        ioeSetErrorString
          (mkIOError doesNotExistErrorType "withBinaryFile" Nothing Nothing)
          "missing file"
  displayError (FileIOError "p" ioe :: FileError ())
    === "p: withBinaryFile: does not exist (missing file)"

prop_fileIOErrorDifferentFilename :: Property
prop_fileIOErrorDifferentFilename = H.propertyOnce $ do
  let ioe =
        ioeSetErrorString
          (mkIOError doesNotExistErrorType "withBinaryFile" Nothing (Just "q"))
          "missing file"
  displayError (FileIOError "p" ioe :: FileError ())
    === "p: q: withBinaryFile: does not exist (missing file)"

prop_createVrfFileWithOwnerPermissions :: Property
prop_createVrfFileWithOwnerPermissions =
  H.propertyOnce . H.moduleWorkspace "help" $ \ws -> do
    file <- H.noteTempFile ws "file"

    result <- liftIO $ writeLazyByteStringFileWithOwnerPermissions (File file) ""

    case result of
      Left err -> failWith Nothing $ docToString $ prettyError @(FileError ()) err
      Right () -> return ()

    fResult <- liftIO . runExceptT $ checkVrfFilePermissions (File file)

    case fResult of
      Left err -> failWith Nothing $ show err
      Right () -> liftIO (removeFile file) >> success

prop_overwriteFileWithOwnerPermissions :: Property
prop_overwriteFileWithOwnerPermissions =
  H.propertyOnce . H.moduleWorkspace "help" $ \ws -> do
    file <- H.noteTempFile ws "file"

    -- Create the target with different contents, to check that overwriting
    -- replaces them.
    firstResult <- liftIO $ writeByteStringFile (File file) "old contents"

    H.leftFail (firstResult :: Either (FileError ()) ())

    -- 'writeByteStringFile' creates the file with umask-dependent permissions,
    -- so loosen them explicitly and verify the file really is group/other
    -- readable: otherwise the owner-only assertion below could pass vacuously
    -- (e.g. under umask 077). Skipped at runtime on Windows, which has no
    -- group/other permission bits to loosen.
    unless isWin32 $ do
      liftIO $ makeGroupOtherReadable file

      preResult <- liftIO . runExceptT $ checkVrfFilePermissions (File file)

      unless (isLeft preResult) $
        failWith Nothing "precondition failed: file is not group/other readable before the overwrite"

    result <- liftIO $ writeLazyByteStringFileWithOwnerPermissions (File file) "new contents"

    H.leftFail (result :: Either (FileError ()) ())

    contents <- liftIO $ BS.readFile file
    contents === "new contents"

    fResult <- liftIO . runExceptT $ checkVrfFilePermissions (File file)

    H.leftFail fResult

    liftIO $ removeFile file

prop_writeSecretsOverwritesItsOwnOutput :: Property
prop_writeSecretsOverwritesItsOwnOutput =
  H.propertyOnce . H.moduleWorkspace "help" $ \ws ->
    -- Windows sets the read-only attribute on the secret files, which blocks
    -- replacing them there (pre-existing behaviour): the rerun-overwrite
    -- guarantee is POSIX-only.
    unless isWin32 $ do
      -- The first run leaves 0400, owner-read-only files behind.
      liftIO $ writeSecrets ws "secret" "key" id ["old"]

      -- The second run must replace them regardless.
      liftIO $ writeSecrets ws "secret" "key" id ["new"]

      contents <- liftIO $ BS.readFile (ws </> "secret.000.key")
      contents === "new"

prop_writeWithOwnerPermissionsToPipe :: Property
prop_writeWithOwnerPermissionsToPipe =
  H.propertyOnce $
    -- POSIX only: Windows has no /dev/fd paths.
    unless isWin32 $ do
      (result, contents) <-
        liftIO . readPipeWrittenThrough $ \path ->
          writeLazyByteStringFileWithOwnerPermissions (File path) "contents"

      H.leftFail (result :: Either (FileError ()) ())
      contents === "contents"

prop_writeWithOwnerPermissionsThroughSymlink :: Property
prop_writeWithOwnerPermissionsThroughSymlink =
  H.propertyOnce . H.moduleWorkspace "symlink" $ \ws ->
    -- POSIX only: creating symbolic links on Windows needs extra privileges.
    unless isWin32 $ do
      let target = ws </> "target"
          link = ws </> "link"

      liftIO $ BS.writeFile target "old contents"
      liftIO $ createFileLink target link

      result <- liftIO $ writeLazyByteStringFileWithOwnerPermissions (File link) "new contents"

      H.leftFail (result :: Either (FileError ()) ())

      isLink <- liftIO $ pathIsSymbolicLink link
      assert isLink

      contents <- liftIO $ BS.readFile target
      contents === "new contents"

prop_writeWithOwnerPermissionsInReadOnlyDirectory :: Property
prop_writeWithOwnerPermissionsInReadOnlyDirectory =
  H.propertyOnce . H.moduleWorkspace "read-only" $ \ws ->
    -- POSIX only: Windows does not stop new files in a read-only directory.
    unless isWin32 $ do
      let directory = ws </> "directory"
          file = directory </> "file"

      liftIO $ createDirectory directory
      liftIO $ BS.writeFile file "old contents"

      -- No new file can be made next to the file, but the file is writable.
      permissions <- liftIO $ getPermissions directory
      liftIO $ setPermissions directory (setOwnerWritable False permissions)

      result <-
        liftIO $
          writeLazyByteStringFileWithOwnerPermissions (File file) "new contents"
            `finally` setPermissions directory permissions

      H.leftFail (result :: Either (FileError ()) ())

      contents <- liftIO $ BS.readFile file
      contents === "new contents"

prop_writeDashToStdout :: Property
prop_writeDashToStdout =
  H.propertyOnce . H.moduleWorkspace "stdout" $ \ws ->
    -- POSIX only, like the pipe test.
    unless isWin32 $ do
      let captured = ws </> "captured"

      (ownerResult, ownerOutput) <-
        liftIO . captureStdout captured $
          writeLazyByteStringFileWithOwnerPermissions (File "-") "owner-only contents"

      H.leftFail (ownerResult :: Either (FileError ()) ())
      assert $ "owner-only contents" `BS.isInfixOf` ownerOutput

      (plainResult, plainOutput) <-
        liftIO . captureStdout captured $
          writeByteStringFile (File "-") "plain contents"

      H.leftFail (plainResult :: Either (FileError ()) ())
      assert $ "plain contents" `BS.isInfixOf` plainOutput

-- | Run the action with standard output going to the file, block buffered, and
-- return the action's result with what reached the file by the time the action
-- returned. Output of other tests running meanwhile may reach the file too.
captureStdout :: FilePath -> IO a -> IO (a, BS.ByteString)
captureStdout file action =
  bracket redirect restore $ \_ -> do
    result <- action
    contents <- BS.readFile file
    pure (result, contents)
 where
  redirect = do
    buffering <- hGetBuffering stdout
    original <- hDuplicate stdout
    withFile file WriteMode (`hDuplicateTo` stdout)
    hSetBuffering stdout (BlockBuffering Nothing)
    pure (original, buffering)
  restore (original, buffering) = do
    hDuplicateTo original stdout
    hClose original
    hSetBuffering stdout buffering

tests :: TestTree
tests =
  testGroup
    "Test.Cardano.Api.IO"
    [ testGroup
        "FileIOError"
        [ testProperty "Matching filename appears once" prop_fileIOErrorMatchingFilename
        , testProperty "Missing filename uses wrapper path" prop_fileIOErrorWithoutFilename
        , testProperty "Different filename preserves both paths" prop_fileIOErrorDifferentFilename
        ]
    , testProperty "Create VRF File with Owner Permissions" prop_createVrfFileWithOwnerPermissions
    , testProperty "Overwrite file with Owner Permissions" prop_overwriteFileWithOwnerPermissions
    , testProperty "writeSecrets overwrites its own output" prop_writeSecretsOverwritesItsOwnOutput
    , testProperty "Write with Owner Permissions to a pipe" prop_writeWithOwnerPermissionsToPipe
    , testProperty
        "Write with Owner Permissions through a symbolic link"
        prop_writeWithOwnerPermissionsThroughSymlink
    , testProperty
        "Write with Owner Permissions in a read-only directory"
        prop_writeWithOwnerPermissionsInReadOnlyDirectory
    , testProperty "Write to standard output for the path -" prop_writeDashToStdout
    ]
