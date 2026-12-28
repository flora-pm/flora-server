{-# LANGUAGE PartialTypeSignatures #-}

module FloraWeb.Pages.Server.Admin where

import Arbiter.Servant qualified as ArbS
import Arbiter.Servant.UI qualified as ArbUI
import Control.Monad (void)
import Control.Monad.IO.Class
import Data.Maybe (isJust)
import Database.PostgreSQL.Entity.DBT
import Effectful (Eff)
import Effectful.Reader.Static (ask)
import Lucid
import Optics.Core
import RequireCallStack
import Servant (HasServer (..))

import Flora.Environment.Env (FeatureEnv (..), FloraEnv (..))
import Flora.Model.Admin.Report
import Flora.Model.User
import Flora.Monad
import FloraJobs.Scheduler
import FloraWeb.Common.Auth
import FloraWeb.Common.Utils (handlerToEff, redirect)
import FloraWeb.Links qualified as Links
import FloraWeb.Pages.Routes.Admin
import FloraWeb.Pages.Server.Admin.Groups qualified as Groups
import FloraWeb.Pages.Templates
  ( ActiveElements (..)
  , TemplateEnv (..)
  , defaultTemplateEnv
  , render
  , templateFromSession
  )
import FloraWeb.Pages.Templates.Admin qualified as Templates
import FloraWeb.Types (AdminArbiterConfig, RouteEffects)

server
  :: RequireCallStack
  => AdminArbiterConfig
  -> Session User
  -> ServerT Routes (Eff RouteEffects)
server arbiterUiConfig session =
  Routes'
    { index = indexHandler session
    , arbiterApi = ArbS.arbiterServerHoisted handlerToEff arbiterUiConfig
    , arbiterUi = ArbUI.adminUIServerHoisted handlerToEff
    , fetchMetadata = fetchMetadataHandler session
    , groups = Groups.server session
    }

indexHandler :: Session User -> FloraM RouteEffects (Html ())
indexHandler session = do
  templateEnv <-
    templateFromSession session defaultTemplateEnv
      >>= \te -> pure $ set (#activeElements % #adminDashboard) True te
  report <- liftIO $ withPool session.floraEnv.pool getReport
  render templateEnv (Templates.index report)

fetchMetadataHandler :: RequireCallStack => Session User -> FloraM RouteEffects FetchMetadataResponse
fetchMetadataHandler session = do
  liftIO $ void $ schedulePackageUploadersJob session.floraEnv.workerEnv
  liftIO $ void $ schedulePackageDeprecationListJob session.floraEnv.workerEnv
  features <- ask @FeatureEnv
  liftIO $ void $ scheduleMissingMetadataJobs session.floraEnv.workerEnv (isJust features.blobStoreImpl)
  pure $ redirect (Links.renderLink Links.adminLink)
