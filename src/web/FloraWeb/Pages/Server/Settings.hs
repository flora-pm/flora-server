module FloraWeb.Pages.Server.Settings
  ( Routes
  , server
  ) where

import Control.Monad.IO.Class
import Data.ByteString.Base32 qualified as Base32
import Data.Text.Encoding qualified as Text
import Effectful
import Effectful.Log (Log)
import Effectful.Reader.Static (Reader)
import Effectful.Reader.Static qualified as Reader
import Effectful.Time (Time)
import Lucid
import Optics.Core
import RequireCallStack
import Sel.HMAC.SHA256 qualified as HMAC
import Servant (HasServer (..))

import Flora.Database
import Flora.Environment.Env
import Flora.Model.User
import Flora.Model.User.Update qualified as Update
import Flora.Monad
import Flora.QRCode qualified as QRCode
import FloraWeb.Common.Auth.TwoFactor qualified as TwoFactor
import FloraWeb.Common.Utils (redirect)
import FloraWeb.Links qualified as Links
import FloraWeb.Pages.Routes.Settings
import FloraWeb.Pages.Templates (render)
import FloraWeb.Pages.Templates.Screens.Settings qualified as Settings
import FloraWeb.Pages.Templates.Types
import FloraWeb.Session
import FloraWeb.Types (FloraEff)

server :: RequireCallStack => ServerT Routes FloraEff
server =
  Routes'
    { index = userSettingsHandler
    , getSecuritySettings = userSecuritySettingsHandler
    , getTwoFactorSettings = getTwoFactorSettingsHandler
    , postTwoFactorSetup = postTwoFactorSetupHandler
    , deleteTwoFactorSetup = deleteTwoFactorSetupHandler
    }

userSettingsHandler :: (IOE :> es, Reader FeatureEnv :> es) => Session User -> FloraM es (Html ())
userSettingsHandler session = do
  let user = session.user
  templateEnv' <- templateFromSession session defaultTemplateEnv
  let templateEnv =
        templateEnv'
          & #title
            .~ "Account settings"
  render templateEnv $
    Settings.dashboard user

userSecuritySettingsHandler :: (IOE :> es, Reader FeatureEnv :> es) => Session User -> FloraM es (Html ())
userSecuritySettingsHandler session = do
  templateEnv' <- templateFromSession session defaultTemplateEnv
  let templateEnv =
        templateEnv'
          & #title
            .~ "Security settings"
  render
    templateEnv
    Settings.securitySettings

getTwoFactorSettingsHandler
  :: ( IOE :> es
     , Reader FeatureEnv :> es
     , Time :> es
     )
  => Session User
  -> FloraM es (Html ())
getTwoFactorSettingsHandler session = do
  let user = session.user
  templateEnv' <- templateFromSession session defaultTemplateEnv
  let templateEnv =
        templateEnv'
          & #title
            .~ "Security settings"
  case user.totpKey of
    Nothing -> do
      userKey <- liftIO HMAC.newAuthenticationKey
      withReadWritePool session.floraEnv.pool $ Update.setupTOTP user.userId userKey
      let uri = TwoFactor.uriFromKey session.floraEnv.domain user.email userKey
      let qrCode =
            QRCode.generateQRCode uri
              & Text.decodeUtf8
      render templateEnv $
        Settings.twoFactorSettings
          qrCode
          (Base32.encodeBase32Unpadded $ HMAC.unsafeAuthenticationKeyToBinary userKey)
    Just userKey -> do
      if user.totpEnabled
        then render templateEnv Settings.twoFactorSettingsRemove
        else do
          let uri = TwoFactor.uriFromKey session.floraEnv.domain user.email userKey
          let qrCode =
                QRCode.generateQRCode uri
                  & Text.decodeUtf8
          render templateEnv $
            Settings.twoFactorSettings
              qrCode
              (Base32.encodeBase32Unpadded $ HMAC.unsafeAuthenticationKeyToBinary userKey)

postTwoFactorSetupHandler
  :: ( IOE :> es
     , Log :> es
     , Reader FeatureEnv :> es
     , Reader FloraEnv :> es
     , Time :> es
     )
  => Session User
  -> TwoFactorConfirmationForm
  -> FloraM es TwoFactorSetupResult
postTwoFactorSetupHandler session TwoFactorConfirmationForm{code = userCode} = do
  FloraEnv{pool} <- Reader.ask
  let user = session.user
  templateEnv' <- templateFromSession session defaultTemplateEnv
  case user.totpKey of
    Nothing -> pure $ TwoFactorSetupNotEnabled (Links.renderLink Links.twoFactorSettingsLink)
    Just userKey -> do
      validated <- liftIO $ TwoFactor.validateTOTP userKey userCode
      if validated
        then do
          withReadWritePool pool $ Update.confirmTOTP user.userId
          pure $ TwoFactorSetupSuccess (Links.renderLink Links.twoFactorSettingsLink)
        else do
          let templateEnv =
                templateEnv'
                  & #title
                    .~ "Security settings"
                  & #flashError
                    ?~ mkError "Code validation failed, please retry"
          let uri = TwoFactor.uriFromKey "localhost" user.email userKey
          let qrCode =
                QRCode.generateQRCode uri
                  & Text.decodeUtf8
          body <-
            render templateEnv $
              Settings.twoFactorSettings
                qrCode
                (Base32.encodeBase32Unpadded $ HMAC.unsafeAuthenticationKeyToBinary userKey)
          pure $ TwoFactorSetupFailure body

deleteTwoFactorSetupHandler :: (IOE :> es, Reader FloraEnv :> es, Time :> es) => Session User -> FloraM es DeleteTwoFactorSetupResponse
deleteTwoFactorSetupHandler session = do
  FloraEnv{pool} <- Reader.ask
  let user = session.user
  withReadWritePool pool $ Update.unSetTOTP user.userId
  pure $ redirect (Links.renderLink Links.securitySettingsLink)
