module FloraWeb.Components.PackageListItem
  ( packageWithExecutableListItem
  , requirementListItem
  )
where

import Data.Foldable (forM_, traverse_)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Time (UTCTime)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Distribution.Text (simpleParse)
import Lucid

import Flora.Model.Component.Types (CanonicalComponent (..), ComponentType (..))
import Flora.Model.Package.Types (ElemRating (..), PackageInfoWithExecutables (..))
import Flora.Model.Requirement (ComponentDependencies, DependencyInfo (..))
import FloraWeb.Components.Icons qualified as Icon
import FloraWeb.Components.PackageCard (PackageCardProps (..), packageCard)
import FloraWeb.Links qualified as Links
import FloraWeb.Pages.Templates (FloraHTML)
import Lucid.Orphans ()

packageWithExecutableListItem :: PackageInfoWithExecutables -> FloraHTML
packageWithExecutableListItem PackageInfoWithExecutables{namespace, name, synopsis, version, license, executables} = do
  let href = href_ (Links.renderLink (Links.packageLink namespace name))
  li_ [class_ "package-list-item"] $
    a_ [href, class_ ""] $ do
      h4_ [class_ "package-list-item__name"]
        $ strong_ [class_ ""] . toHtml
        $ display namespace <> "/" <> display name
      p_ [class_ "package-list-item__synopsis"] $ toHtml synopsis
      div_ [class_ "package-list-item__metadata"] $ do
        span_ [class_ "package-list-item__license"] $ do
          Icon.license
          toHtml license
        span_ [class_ "package-list-item__version"] $ "v" <> toHtml version
        Vector.forM_ executables $ \ElemRating{element} ->
          span_ [class_ "package-list-item__extra_data"] $ do
            Icon.terminal
            toHtml element

requirementListItem :: UTCTime -> ComponentDependencies -> FloraHTML
requirementListItem now allComponentDeps =
  forM_ [minBound .. maxBound] $ \componentType -> do
    let components = filter (\(component, _) -> component.componentType == componentType) (Map.toList allComponentDeps)
    case components of
      []
        | componentType == Library ->
            article_ [class_ "flow"] $ do
              categoryTitle componentType
              p_ [class_ "color-secondary"] "This package does not have any library dependencies."
        | otherwise -> pure ()
      (firstComponent : rest) ->
        article_ [class_ "flow"] $ do
          categoryTitle componentType
          uncurry (componentTitle (componentType == Library)) firstComponent
          traverse_ (uncurry (componentTitle False)) rest
  where
    categoryTitle :: ComponentType -> FloraHTML
    categoryTitle = h3_ [class_ "title-3"] . toHtml . componentCategoryName

    componentTitle :: Bool -> CanonicalComponent -> Vector DependencyInfo -> FloraHTML
    componentTitle isOpen component componentDeps = do
      let open = if isOpen then [open_ ""] else mempty
      details_ ([class_ "details--nobody"] <> open) $ do
        summary_ [class_ "package-component"] $
          h4_ [class_ "inline-block text-large color-raise"] $ do
            toHtml component.componentName
            span_ [class_ "text-small color-secondary"]
              $ toHtml
              $ " (" <> display (Vector.length componentDeps) <> " dependencies)"
        ul_ [class_ "flow", role_ "list"] $
          traverse_ (componentListItems now) componentDeps

componentCategoryName :: ComponentType -> Text
componentCategoryName = \case
  Library -> "Libraries"
  Executable -> "Executables"
  TestSuite -> "Test suites"
  Benchmark -> "Benchmarks"
  ForeignLib -> "Foreign libraries"

componentListItems :: UTCTime -> DependencyInfo -> FloraHTML
componentListItems now DependencyInfo{namespace, name = packageName, latestSynopsis, requirement, latestLicense} = do
  -- let component_ = p_ [class_ "package-list-item__component"] . toHtml
  let link = Links.renderLink (Links.packageLink namespace packageName)
  li_ [] $ do
    packageCard
      now
      PackageCardProps
        { link = link
        , namespace = namespace
        , name = packageName
        , synopsis = latestSynopsis
        , version = simpleParse (Text.unpack requirement)
        , mLastUploadedAt = Nothing
        , mLicense = Just latestLicense
        , exactMatch = False
        }
