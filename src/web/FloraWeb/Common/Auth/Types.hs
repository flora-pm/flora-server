{-# OPTIONS_GHC -Wno-orphans #-}

module FloraWeb.Common.Auth.Types where

import Data.Kind (Type)
import Data.OpenApi ()
import Data.Text (Text)
import Effectful
import Effectful.Error.Static (Error)
import Effectful.Log (Log)
import Effectful.Reader.Static (Reader)
import GHC.Generics
import Servant.API (AuthProtect, FromHttpApiData, ToHttpApiData)
import Servant.Server
import Servant.Server.Experimental.Auth (AuthServerData)

import Flora.Environment.Env
import Flora.Model.PersistentSession
import Flora.Model.User

data Session (a :: Type) = Session
  { sessionId :: PersistentSessionId
  , user :: a
  , floraEnv :: FloraEnv
  , requestID :: Text
  }
  deriving stock (Generic)

newtype SessionCookie = SessionCookie Text
  deriving newtype (Eq, FromHttpApiData, Show, ToHttpApiData)

-- | The effect stack for the development websockets
type FloraDevSocket = Eff [Reader (), Log, Error ServerError, IOE]

type instance
  AuthServerData (AuthProtect "optional-cookie-auth") =
    Session (Maybe User)

type instance
  AuthServerData (AuthProtect "cookie-auth") =
    Session User

newtype AdminSession = AdminSession (Session User)

type instance
  AuthServerData (AuthProtect "cookie-admin") =
    AdminSession
