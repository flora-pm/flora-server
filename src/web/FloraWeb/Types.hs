{-# OPTIONS_GHC -Wno-orphans #-}

module FloraWeb.Types
  ( AdminArbiterConfig
  , FloraEff
  , RouteEffects
  , ServerEffects
  , WebEnv (..)
  )
where

import Arbiter.Servant qualified as ArbS
import Arbiter.Simple (SimpleDb)
import Control.Monad.IO.Class
import Control.Monad.Time (MonadTime (..))
import Effectful
import Effectful.Concurrent (Concurrent)
import Effectful.Error.Static (Error)
import Effectful.Log (Log)
import Effectful.Prometheus
import Effectful.Reader.Static (Reader)
import Effectful.Time (Time)
import GHC.Clock (getMonotonicTime)
import GHC.Generics
import Servant (Handler, ServerError)

import Flora.Environment.Domain (DomainEnv)
import Flora.Environment.Env
import Flora.Model.BlobStore.API
import Flora.Model.Job (JobQueues)

type AdminArbiterConfig = ArbS.ArbiterServerConfig (SimpleDb JobQueues IO) JobQueues

type FloraEff = Eff RouteEffects

type RouteEffects =
  Time
    ': Reader FeatureEnv
    ': BlobStoreAPI
    ': Error ServerError
    ': ServerEffects

type ServerEffects =
  '[ Log
   , Concurrent
   , Metrics AppMetrics
   , Reader DomainEnv
   , Reader FloraEnv
   , IOE
   ]

data WebEnv = WebEnv
  { floraEnv :: FloraEnv
  }
  deriving stock (Generic)

instance MonadTime Handler where
  currentTime = liftIO currentTime
  monotonicTime = liftIO getMonotonicTime
