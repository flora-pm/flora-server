module FloraWeb.Common.Utils where

import Data.Kind (Type)
import Data.Text (Text)
import Effectful
  ( Eff
  , Effect
  , type (:>)
  )
import Effectful.Dispatch.Static (unsafeEff_)
import Effectful.Error.Static (Error, throwError)
import Servant (Handler, Header, Headers, NoContent (..), ServerError, addHeader, runHandler)

import FloraWeb.Common.Auth.Types (SessionCookie)

redirect :: Text -> Headers '[Header "Location" Text] NoContent
redirect destination = addHeader destination NoContent

redirectWithCookie :: Text -> SessionCookie -> Headers '[Header "Location" Text, Header "Set-Cookie" SessionCookie] NoContent
redirectWithCookie destination cookie =
  addHeader destination (addHeader cookie NoContent)

handlerToEff
  :: forall (es :: [Effect]) (a :: Type)
   . Error ServerError :> es
  => Handler a
  -> Eff es a
handlerToEff handler = do
  v <- unsafeEff_ $ Servant.runHandler handler
  either throwError pure v
