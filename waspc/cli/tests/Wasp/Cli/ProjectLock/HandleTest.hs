module Wasp.Cli.ProjectLock.HandleTest where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (ErrorCall (..), bracket, bracket_, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Either (isRight)
import qualified Lukko
import StrongPath (Abs, Dir, Path', (</>))
import qualified StrongPath as SP
import qualified System.Directory as Directory
import System.Info (os)
import Test.Hspec
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Data (ProjectLockData (..))
import Wasp.Cli.ProjectLock.Handle
  ( isDevLockHeld,
    projectLockFileInWaspProjectDir,
    tryWithProjectLock,
    withDevLock,
  )
import Wasp.Project.Common (WaspProjectDir)

spec_ProjectLockHandle :: Spec
spec_ProjectLockHandle = do
  describe "tryWithProjectLock" $ do
    it "acquires the lock and writes isDevSession = False" $
      withTempDir $ \waspProjectDir -> do
        acquired <- tryWithProjectLock waspProjectDir $ return . isRight
        acquired `shouldBe` True
        lockData <- readLockFile waspProjectDir
        ((.isDevSession) <$> lockData) `shouldBe` Just False

    it "retries and succeeds when a brief shared lock is released" $
      withTempDir $ \waspProjectDir -> do
        lockAcquired <- newEmptyMVar
        _ <- forkIO $
          withHeldOsLock waspProjectDir Lukko.SharedLock Nothing $ do
            putMVar lockAcquired ()
            threadDelay 15000
        takeMVar lockAcquired
        acquired <- tryWithProjectLock waspProjectDir $ return . isRight
        acquired `shouldBe` True

    it "returns Left with the holder's lock data when an exclusive lock is held" $
      withTempDir $ \waspProjectDir -> do
        let holderData = ProjectLockData {pid = 12345, isDevSession = False}
        withHeldOsLock waspProjectDir Lukko.ExclusiveLock (Just holderData) $ do
          result <- tryWithProjectLock waspProjectDir $ \case
            Left maybeLockData -> return $ Left maybeLockData
            Right _ -> return $ Right ()
          -- Windows mandatory locks block reading the lock file while held.
          let expected = if isWindows then Left Nothing else Left (Just holderData)
          result `shouldBe` expected

  describe "withDevLock" $ do
    it "resets isDevSession to False when the action throws" $
      withTempDir $ \waspProjectDir -> do
        result <-
          try $
            tryWithProjectLock waspProjectDir $ \case
              Right projectLock -> withDevLock projectLock $ error "boom"
              Left _ -> error "Expected to acquire project lock in fresh temp dir"
        case result of
          Left (ErrorCall _) -> return ()
          Right () -> expectationFailure "Expected action to throw"
        lockData <- readLockFile waspProjectDir
        ((.isDevSession) <$> lockData) `shouldBe` Just False

  describe "isDevLockHeld" $ do
    it "returns False when no lock file exists" $
      withTempDir $ \waspProjectDir ->
        isDevLockHeld waspProjectDir `shouldReturn` False

    it "returns False for a stale lock file with isDevSession = True when no OS lock is held" $
      withTempDir $ \waspProjectDir -> do
        writeLockFile waspProjectDir ProjectLockData {pid = 12345, isDevSession = True}
        isDevLockHeld waspProjectDir `shouldReturn` False

    it "returns False when an exclusive lock is held with isDevSession = False" $
      withTempDir $ \waspProjectDir -> do
        let holderData = ProjectLockData {pid = 12345, isDevSession = False}
        withHeldOsLock waspProjectDir Lukko.ExclusiveLock (Just holderData) $
          isDevLockHeld waspProjectDir `shouldReturn` False

    it "returns True when an exclusive lock is held with isDevSession = True" $
      withTempDir $ \waspProjectDir -> do
        let holderData = ProjectLockData {pid = 12345, isDevSession = True}
        withHeldOsLock waspProjectDir Lukko.ExclusiveLock (Just holderData) $
          -- Windows mandatory locks block reading isDevSession while held.
          isDevLockHeld waspProjectDir `shouldReturn` not isWindows

isWindows :: Bool
isWindows = os == "mingw32"

-- | Holds an OS lock via a raw Lukko FD (bypassing GHC's per-process Handle
-- lock table) so we can test cross-handle lock contention in-process.
withHeldOsLock ::
  Path' Abs (Dir WaspProjectDir) ->
  Lukko.LockMode ->
  Maybe ProjectLockData ->
  IO a ->
  IO a
withHeldOsLock waspProjectDir lockMode maybeLockData action = do
  let lockFilePath = waspProjectDir </> projectLockFileInWaspProjectDir
  Directory.createDirectoryIfMissing True $ SP.fromAbsDir $ SP.parent lockFilePath
  mapM_ (writeLockFile waspProjectDir) maybeLockData
  bracket (Lukko.fdOpen $ SP.fromAbsFile lockFilePath) Lukko.fdClose $ \fd ->
    bracket_ (Lukko.fdLock fd lockMode) (Lukko.fdUnlock fd) action

writeLockFile :: Path' Abs (Dir WaspProjectDir) -> ProjectLockData -> IO ()
writeLockFile waspProjectDir lockData = do
  let lockFilePath = waspProjectDir </> projectLockFileInWaspProjectDir
  Directory.createDirectoryIfMissing True $ SP.fromAbsDir $ SP.parent lockFilePath
  BL.writeFile (SP.fromAbsFile lockFilePath) $ Aeson.encode lockData

readLockFile :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe ProjectLockData)
readLockFile waspProjectDir = do
  let lockFilePath = waspProjectDir </> projectLockFileInWaspProjectDir
  Aeson.decodeStrict <$> B.readFile (SP.fromAbsFile lockFilePath)
