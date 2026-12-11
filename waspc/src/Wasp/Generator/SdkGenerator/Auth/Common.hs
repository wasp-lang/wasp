module Wasp.Generator.SdkGenerator.Auth.Common where

import Data.Maybe (fromMaybe)
import qualified Wasp.AppSpec.App.Auth as AS.Auth

getOnAuthSucceededRedirectToOrDefault :: AS.Auth.Auth -> String
getOnAuthSucceededRedirectToOrDefault auth = fromMaybe "/" auth.onAuthSucceededRedirectTo
