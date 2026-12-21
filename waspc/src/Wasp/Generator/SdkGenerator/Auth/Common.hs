module Wasp.Generator.SdkGenerator.Auth.Common where

import Data.Maybe (fromMaybe)
import Wasp.AppSpec.App.Auth qualified as AS.Auth

getOnAuthSucceededRedirectToOrDefault :: AS.Auth.Auth -> String
getOnAuthSucceededRedirectToOrDefault auth = fromMaybe "/" auth.onAuthSucceededRedirectTo
