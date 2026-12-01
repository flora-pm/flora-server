{-# LANGUAGE AllowAmbiguousTypes #-}

module FloraWeb.Session
  ( module FloraWeb.Common.Auth.Types
  , sessionCookieName
  , themeCookieName
  , renderSessionCookie
  , renderEmptySessionCookie
  , lookupSessionId
  , lookupTheme
  , craftSessionCookie
  , emptySessionCookie
  , orServerError
  , getEnv
  )
where

import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID qualified as UUID
import Effectful (Eff, type (:>))
import Effectful.Error.Static (Error, throwError)
import Effectful.Internal.Monad (unsafeEff_)
import Log qualified
import Senbei qualified
import Servant (ServerError, err500)

import Flora.Environment.Env (FloraEnv)
import Flora.Model.PersistentSession
import Flora.Monad
import FloraWeb.Common.Auth.Types
import FloraWeb.Types (fetchFloraEnv)

newtype SessionIdCookie = SessionIdCookie PersistentSessionId

instance Senbei.HasCookie SessionIdCookie where
  toCookieValue (SessionIdCookie (PersistentSessionId uuid)) = UUID.toText uuid
  fromCookieValue value =
    maybe
      (Left $ "Invalid session id: " <> value)
      (Right . SessionIdCookie . PersistentSessionId)
      (UUID.fromText value)

newtype ThemeCookie = ThemeCookie Text

instance Senbei.HasCookie ThemeCookie where
  toCookieValue (ThemeCookie theme) = theme
  fromCookieValue = Right . ThemeCookie

data ClearedCookie = ClearedCookie

instance Senbei.HasCookie ClearedCookie where
  toCookieValue ClearedCookie = ""
  fromCookieValue "" = Right ClearedCookie
  fromCookieValue value = Left $ "Cookie is not empty: " <> value

getEnv :: Session a -> Eff es FloraEnv
getEnv Session{webEnvStore} = do
  unsafeEff_ $ fetchFloraEnv webEnvStore

sessionCookieName :: Either Text Senbei.CookieName
sessionCookieName = first Text.show $ Senbei.mkNonEmptyRestrictedText "flora_server_session"

themeCookieName :: Either Text Senbei.CookieName
themeCookieName = first Text.show $ Senbei.mkNonEmptyRestrictedText "theme"

sessionCookieSettings :: Senbei.Expiry -> Either Text Senbei.CookieSettings
sessionCookieSettings expiry = do
  path <- first Text.show $ Senbei.mkNonEmptyRestrictedText "/"
  pure
    Senbei.defaultCookieSettings
      { Senbei.cookiePath = Just path
      , Senbei.cookieExpiry = expiry
      , Senbei.cookieHttpOnly = True
      , Senbei.cookieSameSite = Senbei.Strict Senbei.Secure
      }

renderSessionCookie :: PersistentSessionId -> Either Text SessionCookie
renderSessionCookie sessionId = do
  expiry <- first Text.show $ Senbei.mkMaxAge 604800
  serialiseSessionCookie expiry (SessionIdCookie sessionId)

renderEmptySessionCookie :: Either Text SessionCookie
renderEmptySessionCookie = do
  expiry <- first Text.show $ Senbei.mkMaxAge 0
  serialiseSessionCookie expiry ClearedCookie

serialiseSessionCookie :: Senbei.HasCookie t => Senbei.Expiry -> t -> Either Text SessionCookie
serialiseSessionCookie expiry value = do
  name <- sessionCookieName
  settings <- sessionCookieSettings expiry
  first Text.show $ SessionCookie <$> Senbei.toSetCookie settings name value

lookupSessionId :: Senbei.CookieName -> Text -> Maybe PersistentSessionId
lookupSessionId name cookies = (\(SessionIdCookie sessionId) -> sessionId) <$> lookupCookie name cookies

lookupTheme :: Senbei.CookieName -> Text -> Maybe Text
lookupTheme name cookies = (\(ThemeCookie theme) -> theme) <$> lookupCookie name cookies

lookupCookie :: Senbei.HasCookie t => Senbei.CookieName -> Text -> Maybe t
lookupCookie name cookies = either (const Nothing) Just $ Senbei.findCookieByName name cookies

craftSessionCookie :: Error ServerError :> es => PersistentSessionId -> FloraM es SessionCookie
craftSessionCookie sessionId = orServerError $ renderSessionCookie sessionId

emptySessionCookie :: Error ServerError :> es => FloraM es SessionCookie
emptySessionCookie = orServerError renderEmptySessionCookie

orServerError :: Error ServerError :> es => Either Text a -> FloraM es a
orServerError = \case
  Right a -> pure a
  Left err -> do
    Log.logAttention_ $ "Cookie handling failed: " <> err
    throwError err500
