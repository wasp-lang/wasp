module Wasp.Reporter
  ( Reporter (..),
  )
where

import Wasp.Message qualified as Msg

-- | How Wasp says things to the user.
newtype Reporter = Reporter
  { send :: Msg.Message -> IO ()
  }
