module Wasp.Cli.Command.News.Fetching
  ( fetchNewsWithTimeout,
    fetchNews,
  )
where

import Data.Functor ((<&>))
import Data.Maybe (fromMaybe)
import System.Environment (lookupEnv)
import System.Timeout (timeout)
import Wasp.Cli.Command.News.Core (NewsEntry)
import Wasp.Util.Network.HTTP (HttpJsonError (..), httpGetJSON)

fetchNewsWithTimeout :: Int -> IO (Either String [NewsEntry])
fetchNewsWithTimeout timeoutSeconds =
  timeout timeoutMicroseconds fetchNews <&> fromMaybe (Left "News fetching timed out")
  where
    timeoutMicroseconds = timeoutSeconds * 1000000

fetchNews :: IO (Either String [NewsEntry])
fetchNews = do
  waspNewsUrl <- fromMaybe "https://news.wasp.sh" <$> lookupEnv "WASP_NEWS_SERVER_URL"

  httpGetJSON waspNewsUrl <&> \case
    Left (HttpRequestError _) -> Left "Failed to fetch news from server."
    Left (JsonDecodeError _) -> Left "Failed to decode news JSON. This is a temporary problem with the Wasp News server."
    Right news -> Right news
