module FloraWeb.Components.PaginationNav where

import Control.Monad (when)
import Data.Function
import Data.Text (Text)
import Lucid (a_, class_, href_, nav_)
import Servant.API (toUrlPiece)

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
mkURL ListAllPackages pageNumber =
  "/" <> toUrlPiece (Links.packageIndexLink pageNumber)
mkURL (ListAllPackagesInNamespace namespace) pageNumber =
  Links.namespaceLink namespace pageNumber
    & Links.renderLink
    & \l -> "/" <> l
mkURL (SearchPackages searchTerm) pageNumber =
  "/" <> toUrlPiece (Links.packageSearchLink searchTerm pageNumber)
mkURL (DependentsOf namespace packageName mbSearchString) pageNumber =
  case mbSearchString of
    Nothing -> Links.dependentsPage namespace packageName pageNumber
    Just searchString -> Links.dependentsPage namespace packageName pageNumber <> "q=" <> toUrlPiece searchString
mkURL (SearchExecutable searchString) pageNumber =
  "/" <> toUrlPiece (Links.packageWithExecutable pageNumber searchString)
mkURL (SearchInAdvisories searchString) pageNumber =
  "/" <> toUrlPiece (Links.searchInAdvisories pageNumber searchString)
