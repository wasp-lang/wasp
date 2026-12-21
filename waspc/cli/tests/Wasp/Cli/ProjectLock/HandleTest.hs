{-# LANGUAGE CPP #-}

module Wasp.Cli.ProjectLock.HandleTest where

import Control.Exception (bracket)
import StrongPath qualified as SP
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Wasp.Cli.ProjectLock.Handle
  ( ProjectLock,
    acquireProjectLock,
    releaseProjectLock,
  )
#if !defined(mingw32_HOST_OS)
import Control.Exception (IOException, try)
import Control.Monad (filterM)
import StrongPath ((</>))
import System.Exit (ExitCode (ExitFailure))
import System.Posix.Files qualified as PosixFiles
import System.Posix.IO qualified as PosixIO
import System.Posix.Types (Fd (Fd))
import System.Process (readProcessWithExitCode)
import Wasp.Cli.ProjectLock.Handle (projectLockFileInWaspProjectDir)
#endif

spec_acquireProjectLock :: Spec
spec_acquireProjectLock = do
  describe "acquireProjectLock" $ do
    it "acquires and releases the project lock" $ do
      withSystemTempDirectory "wasp-project-lock-test" $ \tmpDir -> do
        projectDir <- SP.parseAbsDir tmpDir
        withAcquiredProjectLock projectDir $ \_ -> return ()
        withAcquiredProjectLock projectDir $ \_ -> return ()

#if !defined(mingw32_HOST_OS)
    it "marks the lock file descriptor close-on-exec so child processes do not inherit it" $ do
      withSystemTempDirectory "wasp-project-lock-cloexec-test" $ \tmpDir -> do
        projectDir <- SP.parseAbsDir tmpDir
        let lockFilePath = SP.fromAbsFile $ projectDir </> projectLockFileInWaspProjectDir
        withAcquiredProjectLock projectDir $ \_ -> do
          findOpenFdsForPath lockFilePath >>= \case
            [lockFd@(Fd fdNum)] -> do
              PosixIO.queryFdOption lockFd PosixIO.CloseOnExec `shouldReturn` True
              (exitCode, _, _) <-
                readProcessWithExitCode "sh" ["-c", "test -e /dev/fd/" ++ show fdNum] ""
              exitCode `shouldBe` ExitFailure 1
            other ->
              expectationFailure $
                "Expected exactly 1 open fd for lock file, found: " ++ show other
#endif

withAcquiredProjectLock ::
  SP.Path' SP.Abs (SP.Dir a) ->
  (ProjectLock -> IO ()) ->
  IO ()
withAcquiredProjectLock projectDir action =
  bracket
    (acquireProjectLock (SP.castDir projectDir) Nothing)
    (mapM_ releaseProjectLock)
    $ \case
      Right lock -> action lock
      Left _ -> expectationFailure "Expected to acquire project lock, but it was already held"

#if !defined(mingw32_HOST_OS)
findOpenFdsForPath :: FilePath -> IO [Fd]
findOpenFdsForPath path = do
  targetStatus <- PosixFiles.getFileStatus path
  let targetId = (PosixFiles.deviceID targetStatus, PosixFiles.fileID targetStatus)
  filterM (pointsToSameFile targetId) [Fd n | n <- [3 .. 1024]]
  where
    pointsToSameFile targetId fd =
      try (PosixFiles.getFdStatus fd) >>= \case
        Left (_ :: IOException) -> return False
        Right fdStatus ->
          return $ (PosixFiles.deviceID fdStatus, PosixFiles.fileID fdStatus) == targetId
#endif
