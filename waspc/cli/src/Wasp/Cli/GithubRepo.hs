module Wasp.Cli.GithubRepo where

import Data.List (intercalate)
import StrongPath (Abs, Dir, Path', Rel)
import Wasp.Cli.Archive (fetchArchiveAndCopySubdirToDisk)
import Wasp.Util.Network.HTTP (checkUrlExists)

data GithubRepoRef = GithubRepoRef
  { repoOwner :: GithubRepoOwner,
    repoName :: GithubRepoName,
    -- Which point in repo history to download (a branch or commit hash).
    repoTagName :: GithubRepoReferenceName
  }
  deriving (Show, Eq)

type GithubRepoOwner = String

type GithubRepoName = String

type GithubRepoReferenceName = String

type GithubReleaseArchiveName = String

checkGitHubReleaseExists :: GithubRepoRef -> IO Bool
checkGitHubReleaseExists githubRepoRef =
  checkUrlExists $ getGithubReleaseURL githubRepoRef
  where
    getGithubReleaseURL :: GithubRepoRef -> String
    getGithubReleaseURL
      GithubRepoRef
        { repoName,
          repoOwner,
          repoTagName
        } =
        intercalate "/" ["https://github.com", repoOwner, repoName, "releases", "tag", repoTagName]

fetchFolderFromGithubReleaseArchiveToDisk ::
  GithubRepoRef ->
  GithubReleaseArchiveName ->
  Path' (Rel archiveRoot) (Dir folderInArchive) ->
  Path' Abs (Dir destinationDir) ->
  IO (Either String ())
fetchFolderFromGithubReleaseArchiveToDisk githubRepoRef assetName folderInArchiveRoot destinationOnDisk = do
  let downloadUrl = getGithubReleaseArchiveDownloadURL githubRepoRef assetName

  fetchArchiveAndCopySubdirToDisk downloadUrl folderInArchiveRoot destinationOnDisk
  where
    getGithubReleaseArchiveDownloadURL :: GithubRepoRef -> GithubReleaseArchiveName -> String
    getGithubReleaseArchiveDownloadURL
      GithubRepoRef
        { repoName,
          repoOwner,
          repoTagName
        }
      assetName' =
        intercalate "/" ["https://github.com", repoOwner, repoName, "releases", "download", repoTagName, assetName']
