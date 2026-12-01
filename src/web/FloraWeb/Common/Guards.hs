{-# LANGUAGE IncoherentInstances #-}

module FloraWeb.Common.Guards where

import Control.Monad (unless)
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful
import Effectful.Error.Static (Error, throwError)
import Effectful.Reader.Static (Reader)
import Effectful.Reader.Static qualified as Reader
import Log qualified
import Optics.Core
import Servant (ServerError, err403)

import Flora.Database
import Flora.Environment.Env
import Flora.Model.Package.Types
import Flora.Model.PackageIndex.Query as Query
import Flora.Model.PackageIndex.Types (PackageIndex)
import Flora.Model.User (User)
import Flora.Monad
import FloraWeb.Pages.Routes.Sessions
import FloraWeb.Pages.Templates
import FloraWeb.Pages.Templates.Screens.Sessions qualified as Sessions
import FloraWeb.Session (Session)

guardThatPackageIndexExists
  :: (IOE :> es, Reader FloraEnv :> es)
  => Namespace
  -> (Namespace -> FloraM es PackageIndex)
  -- ^ Action to run if the package index does not exist
  -> FloraM es PackageIndex
guardThatPackageIndexExists namespace action = do
  FloraEnv{pool} <- Reader.ask
  result <-
    withReadOnlyPool pool $
      Query.getPackageIndexByName (extractNamespaceText namespace)
  case result of
    Just packageIndex -> pure packageIndex
    Nothing -> action namespace

guardThatUserHasProvidedTOTP
  :: (IOE :> es, Reader FeatureEnv :> es)
  => Session (Maybe User)
  -> Maybe Text
  -> (Text -> FloraM es CreateSessionResult)
  -> FloraM es CreateSessionResult
guardThatUserHasProvidedTOTP session mTOTP totpAction = do
  case mTOTP of
    Just totp -> totpAction totp
    Nothing -> do
      Log.logInfo_ "User did not provide a TOTP code"
      templateDefaults <- templateFromSession session defaultTemplateEnv
      let templateEnv =
            templateDefaults
              & (#flashError ?~ mkError "Must provide an OTP code")
      body <- render templateEnv Sessions.newSession
      pure $ AuthenticationFailure body

guardThatRequestIsSameOrigin
  :: Error ServerError :> es
  => Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> FloraM es ()
guardThatRequestIsSameOrigin secFetchSite origin host =
  unless (isSameOriginRequest secFetchSite origin host) $ do
    Log.logAttention_ "Cross-origin request rejected"
    throwError err403

isSameOriginRequest :: Maybe Text -> Maybe Text -> Maybe Text -> Bool
isSameOriginRequest secFetchSite origin host =
  case (secFetchSite, origin) of
    (Just site, _) -> site `elem` ["same-origin", "none"]
    (Nothing, Nothing) -> True
    (Nothing, Just o) -> Just (Text.drop 3 $ snd $ Text.breakOn "://" o) == host
