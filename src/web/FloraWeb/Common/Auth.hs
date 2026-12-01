module FloraWeb.Common.Auth
  ( module FloraWeb.Common.Auth.Types
  , OptionalAuthContext
  , StrictAuthContext
  , AdminAuthContext
  , optionalAuthHandler
  , strictAuthHandler
  , adminAuthHandler
  )
where

import Control.Monad.Except qualified as T
import Data.Function ((&))
import Data.Kind (Type)
import Data.List qualified as List
import Data.Pool
import Data.Text (Text)
import Data.Text.Display
import Data.Text.Encoding qualified as Text
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
import Database.PostgreSQL.Simple qualified as PG
import Effectful
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Effectful.Log qualified as Log
import Log
import Network.HTTP.Types (hCookie)
import Network.Wai
import RequireCallStack
import Servant.Server
import Servant.Server.Experimental.Auth (AuthHandler, mkAuthHandler)

import Flora.Database
import Flora.Environment.Env
import Flora.Model.PersistentSession
import Flora.Model.User
import Flora.Model.User.Query
import Flora.Monad
import FloraWeb.Common.Auth.Types
import FloraWeb.Session
import FloraWeb.Types

type OptionalAuthContext = AuthHandler Request (Session (Maybe User))
type StrictAuthContext = AuthHandler Request (Session User)
type AdminAuthContext = AuthHandler Request AdminSession

optionalAuthHandler :: RequireCallStack => Logger -> FloraEnv -> OptionalAuthContext
optionalAuthHandler logger floraEnv =
  mkAuthHandler
    ( \request ->
        handler floraEnv request
          & Log.runLog ("flora-server-" <> display floraEnv.environment) logger defaultLogLevel
          & effToHandler
    )

strictAuthHandler :: RequireCallStack => Logger -> FloraEnv -> StrictAuthContext
strictAuthHandler logger floraEnv =
  mkAuthHandler
    ( \request ->
        requireUserHandler floraEnv request
          & Log.runLog ("flora-server-" <> display floraEnv.environment) logger defaultLogLevel
          & effToHandler
    )

adminAuthHandler :: RequireCallStack => Logger -> FloraEnv -> AdminAuthContext
adminAuthHandler logger floraEnv =
  mkAuthHandler
    ( \request ->
        (AdminSession <$> requireAdminHandler floraEnv request)
          & Log.runLog ("flora-server-" <> display floraEnv.environment) logger defaultLogLevel
          & effToHandler
    )

requireUserHandler
  :: (Error ServerError :> es, IOE :> es)
  => FloraEnv
  -> Request
  -> FloraM es (Session User)
requireUserHandler floraEnv req = do
  let cookies = getCookieHeader req
  mbPersistentSessionId <- getSessionId cookies
  mUserInfo <- getInTheFuckingSessionShinji floraEnv.pool mbPersistentSessionId
  requestID <- liftIO $ getRequestID req
  (user, sessionId) <- do
    case mUserInfo of
      Nothing -> throwError $ err401{errBody = "Log-in first"}
      Just (user, userSession) -> pure (user, userSession.persistentSessionId)
  webEnvStore <- liftIO $ newWebEnvStore (WebEnv floraEnv)
  pure $ Session sessionId user webEnvStore requestID

handler
  :: (Error ServerError :> es, IOE :> es)
  => FloraEnv
  -> Request
  -> FloraM es (Session (Maybe User))
handler floraEnv req = do
  let cookies = getCookieHeader req
  theme <- getTheme cookies
  mbPersistentSessionId <- getSessionId cookies
  mUserInfo <- getInTheFuckingSessionShinji floraEnv.pool mbPersistentSessionId
  requestID <- liftIO $ getRequestID req
  (user, sessionId) <- do
    case mUserInfo of
      Nothing -> do
        nSessionId <- liftIO newPersistentSessionId
        pure (Nothing, nSessionId)
      Just (user, userSession) -> pure (Just user, userSession.persistentSessionId)
  webEnvStore <- liftIO $ newWebEnvStore (WebEnv $ floraEnv{theme = theme})
  pure $ Session sessionId user webEnvStore requestID

requireAdminHandler
  :: (Error ServerError :> es, IOE :> es)
  => FloraEnv
  -> Request
  -> FloraM es (Session User)
requireAdminHandler floraEnv req = do
  let cookies = getCookieHeader req
  mbPersistentSessionId <- getSessionId cookies
  mUserInfo <- getInTheFuckingSessionShinji floraEnv.pool mbPersistentSessionId
  requestID <- liftIO $ getRequestID req
  (user, sessionId) <- do
    case mUserInfo of
      Nothing -> throwError $ err401{errBody = "Log-in first"}
      Just (user, userSession) ->
        if user.userFlags.isAdmin
          then pure (user, userSession.persistentSessionId)
          else throwError $ err404{errBody = "Not Found"}
  webEnvStore <- liftIO $ newWebEnvStore (WebEnv floraEnv)
  pure $ Session sessionId user webEnvStore requestID

getCookieHeader :: Request -> Text
getCookieHeader req =
  maybe "" Text.decodeUtf8Lenient (List.lookup hCookie (requestHeaders req))

getRequestID :: Request -> IO Text
getRequestID req = do
  let headers = requestHeaders req
  case List.lookup "X-Request-ID" headers of
    Nothing -> fmap UUID.toText UUID.nextRandom
    Just requestID -> pure $ Text.decodeUtf8 requestID

getTheme :: Error ServerError :> es => Text -> FloraM es (Maybe Text)
getTheme cookies = do
  name <- orServerError themeCookieName
  pure $ lookupTheme name cookies

getSessionId :: Error ServerError :> es => Text -> FloraM es (Maybe PersistentSessionId)
getSessionId cookies = do
  name <- orServerError sessionCookieName
  pure $ lookupSessionId name cookies

-- | Resolve the session and its user in a single read-only transaction, so an
-- authenticated request draws one pooled connection instead of two.
getInTheFuckingSessionShinji
  :: (Error ServerError :> es, IOE :> es)
  => Pool PG.Connection
  -> Maybe PersistentSessionId
  -> FloraM es (Maybe (User, PersistentSession))
getInTheFuckingSessionShinji _ Nothing = pure Nothing
getInTheFuckingSessionShinji pool (Just persistentSessionId) = do
  result <- withReadOnlyPool pool $ do
    mUserSession <- getPersistentSession persistentSessionId
    case mUserSession of
      Nothing -> pure Nothing
      Just userSession -> do
        mUser <- getUserById userSession.userId
        pure (Just (userSession, mUser))
  case result of
    Nothing -> pure Nothing
    Just (_, Nothing) -> throwError (err403{errBody = "Invalid Cookie"})
    Just (userSession, Just user) -> pure (Just (user, userSession))

effToHandler
  :: forall (a :: Type)
   . ()
  => Eff '[Error ServerError, IOE] a
  -> Handler a
effToHandler computation = do
  v <- liftIO . runEff . runErrorNoCallStack @ServerError $ computation
  either T.throwError pure v
