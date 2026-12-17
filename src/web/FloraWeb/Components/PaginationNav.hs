module FloraWeb.Components.PaginationNav where

import Control.Monad (when)
import Data.Text (Text)
import Lucid (a_, class_, href_, nav_)

import Data.Positive
import Flora.Domain.Search (SearchAction (..))
import FloraWeb.Common.Pagination
import FloraWeb.Components.Icons qualified as Icons
import FloraWeb.Components.Utils
import FloraWeb.Links qualified as Links
import FloraWeb.Pages.Templates (FloraHTML)

paginationNav
  :: Word
  -- ^ Total results
  -> Positive Word
  -- ^ Current page
  -> SearchAction
  -- ^ Search term
  -> FloraHTML
paginationNav totalResults currentPage searchAction = do
  let lastPage = totalPages totalResults
  let disablePreviousButton = currentPage == 1
  let disableNextButton = currentPage.unPositive == lastPage
  nav_ [class_ "pagination", ariaLabel_ "Pagination"] $ do
    when (currentPage.unPositive < lastPage) $
      a_
        [ class_ "pagination-more btn btn--big"
        , href_ (mkURL searchAction (currentPage + 1) <> "#content")
        ]
        "Load More"
    a_
      [ class_ ("pagination-secondary btn" <> (if disablePreviousButton then " btn--disabled" else ""))
      , href_ (mkURL searchAction (currentPage - 1) <> "#content")
      , ariaLabel_ "Previous page"
      ]
      Icons.arrowLeft
    a_
      [ class_ ("pagination-secondary btn" <> (if disableNextButton then " btn--disabled" else ""))
      , href_ (mkURL searchAction (currentPage + 1) <> "#content")
      , ariaLabel_ "Next page"
      ]
      Icons.arrowRight

mkURL :: SearchAction -> Positive Word -> Text
mkURL searchAction pageNumber =
  Links.renderLink $ case searchAction of
    ListAllPackages -> Links.packageIndexLink pageNumber
    ListAllPackagesInNamespace namespace -> Links.namespaceLink namespace pageNumber
    SearchPackages searchTerm -> Links.packageSearchLink searchTerm pageNumber
    DependentsOf namespace packageName mbSearchString -> Links.packageDependents namespace packageName pageNumber mbSearchString
    SearchExecutable searchString -> Links.packageSearchLink searchString pageNumber
    SearchInAdvisories searchString -> Links.packageSearchLink searchString pageNumber
