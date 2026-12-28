module FloraWeb.Components.PackageListItem
  ( packageWithExecutableListItem
  , requirementListItem
  , SystemDependencyCase (..)
  , SystemDependencyEntry (..)
  , groupSystemDependencies
  , hasCommonRequirement
  )
where

import Control.Monad
import Data.Foldable
import Data.List.NonEmpty qualified as NE
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Time (UTCTime)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Distribution.Text (simpleParse)
import Distribution.Types.Condition
import Distribution.Types.ConfVar
import Lucid

import Distribution.Orphans.ConfVar
import Flora.Model.Component.Types (CanonicalComponent (..), ComponentType (..))
import Flora.Model.Package.Types (ElemRating (..), PackageInfoWithExecutables (..))
import Flora.Model.Requirement (ComponentDependencies, DependencyInfo (..))
import Flora.Model.SystemLibrary.Types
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

requirementListItem :: UTCTime -> ComponentDependencies -> ComponentSystemDependencies -> FloraHTML
requirementListItem now allComponentDeps allSystemDeps =
  forM_ [minBound .. maxBound] $ \componentType -> do
    let components = filter (\(component, _) -> component.componentType == componentType) (Map.toList allDeps)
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
    allDeps :: Map.Map CanonicalComponent (Vector DependencyInfo, Vector SystemDependencyInfo)
    allDeps =
      Map.unionWith
        (<>)
        ((,Vector.empty) <$> allComponentDeps)
        ((Vector.empty,) <$> allSystemDeps)

    categoryTitle :: ComponentType -> FloraHTML
    categoryTitle = h3_ [class_ "title-3"] . toHtml . componentCategoryName

    componentTitle :: Bool -> CanonicalComponent -> (Vector DependencyInfo, Vector SystemDependencyInfo) -> FloraHTML
    componentTitle isOpen component (componentDeps, systemDeps) = do
      let open = if isOpen then [open_ ""] else mempty
          systemEntries = groupSystemDependencies systemDeps
          systemCount =
            if null systemEntries
              then ""
              else ", " <> display (length systemEntries) <> " system"
      details_ ([class_ "details--nobody"] <> open) $ do
        summary_ [class_ "package-component"] $
          h4_ [class_ "inline-block text-large color-raise"] $ do
            toHtml component.componentName
            span_ [class_ "text-small color-secondary"]
              $ toHtml
              $ " (" <> display (Vector.length componentDeps) <> " dependencies" <> systemCount <> ")"
        unless (Vector.null componentDeps)
          $ ul_ [class_ "flow", role_ "list"]
          $ traverse_ (componentListItems now) componentDeps
        unless (null systemEntries) $
          systemDependencies systemEntries

data SystemDependencyCase = SystemDependencyCase
  { requirement :: Maybe Text
  , condition :: Maybe (Condition ConfVar)
  }
  deriving stock (Eq, Show)

data SystemDependencyEntry = SystemDependencyEntry
  { kind :: SystemLibraryKind
  , name :: SystemLibraryName
  , cases :: NE.NonEmpty SystemDependencyCase
  }
  deriving stock (Eq, Show)

groupSystemDependencies :: Vector SystemDependencyInfo -> [SystemDependencyEntry]
groupSystemDependencies =
  fmap toEntry . NE.groupAllWith (\info -> (info.kind, info.name)) . Vector.toList
  where
    toEntry :: NE.NonEmpty SystemDependencyInfo -> SystemDependencyEntry
    toEntry infos =
      SystemDependencyEntry
        { kind = (NE.head infos).kind
        , name = (NE.head infos).name
        , cases = NE.nub (toCase <$> infos)
        }

    toCase :: SystemDependencyInfo -> SystemDependencyCase
    toCase info = SystemDependencyCase{requirement = info.requirement, condition = info.condition}

hasCommonRequirement :: SystemDependencyEntry -> Bool
hasCommonRequirement entry =
  all (\dependencyCase -> dependencyCase.requirement == (NE.head entry.cases).requirement) entry.cases

systemDependencies :: [SystemDependencyEntry] -> FloraHTML
systemDependencies entries =
  div_ [class_ "flow"] $ do
    h5_ [class_ "text-small color-secondary"] "System dependencies"
    ul_ [class_ "system-dependencies", role_ "list"] $
      traverse_ systemDependencyListItem entries

systemDependencyListItem :: SystemDependencyEntry -> FloraHTML
systemDependencyListItem entry@SystemDependencyEntry{kind, name, cases = firstCase NE.:| otherCases} =
  li_ [class_ "system-dependencies-entry"] $ do
    div_ [class_ "cluster cluster--small"] $ do
      span_ [class_ ("badge system-dependencies-kind " <> kindBadgeClass kind)] $ do
        span_ [class_ "sr-only"] "Kind: "
        toHtml (display kind)
      span_ [class_ "color-raise"] (toHtml (display name))
      when (hasCommonRequirement entry) $ versionRange firstCase
      if null otherCases
        then forM_ firstCase.condition clauses
        else
          span_ [class_ "color-secondary text-small"]
            $ toHtml
            $ "needed in " <> display (length entry.cases) <> " cases"
    unless (null otherCases) $
      ul_ [class_ "system-dependencies-cases", role_ "list"] $
        do
          caseListItem False firstCase
          traverse_ (caseListItem True) otherCases
  where
    versionRange :: SystemDependencyCase -> FloraHTML
    versionRange dependencyCase =
      forM_ dependencyCase.requirement $ \range ->
        span_ [class_ "color-secondary text-small"] $ do
          span_ [class_ "sr-only"] "Version: "
          toHtml range

    clauses :: Condition ConfVar -> FloraHTML
    clauses condition =
      span_ [class_ "system-dependencies-clauses"] $ do
        let allClauses = conjuncts condition
        srOnly "Condition: "
        sequence_ (NE.intersperse (srOnly " and ") (clause (length allClauses > 1) <$> allClauses))

    clause :: Bool -> Condition ConfVar -> FloraHTML
    clause hasSiblings conjunct =
      code_ [class_ "badge system-dependencies-clause"] $
        if isDisjunction conjunct && hasSiblings
          then srOnly "(" >> toHtml (display conjunct) >> srOnly ")"
          else toHtml (display conjunct)

    isDisjunction :: Condition ConfVar -> Bool
    isDisjunction = \case
      COr _ _ -> True
      _ -> False

    srOnly :: Text -> FloraHTML
    srOnly = span_ [class_ "sr-only"] . toHtml

    caseListItem :: Bool -> SystemDependencyCase -> FloraHTML
    caseListItem withSeparator dependencyCase =
      li_ [class_ "system-dependencies-case"] $ do
        when withSeparator $
          span_ [class_ "system-dependencies-or text-small"] "or"
        unless (hasCommonRequirement entry) $ versionRange dependencyCase
        maybe
          (span_ [class_ "color-secondary text-small"] "always")
          clauses
          dependencyCase.condition

kindBadgeClass :: SystemLibraryKind -> Text
kindBadgeClass = \case
  PkgConfig -> "badge--info"
  ExtraLibrary -> "badge--brand"
  Framework -> "badge--valid"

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
