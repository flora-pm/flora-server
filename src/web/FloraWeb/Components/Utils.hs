module FloraWeb.Components.Utils where

import Data.Text (Text)
import Data.Text qualified as Text
import Lucid
import Lucid.Base (makeAttributes)

import FloraWeb.Pages.Templates.Types (FloraHTML)

ariaCurrent_ :: Text -> Attributes
ariaCurrent_ = makeAttributes "aria-current"

text :: Text -> FloraHTML
text = toHtml

property_ :: Text -> Attributes
property_ = makeAttributes "property"

autocorrect_ :: Text -> Attributes
autocorrect_ = makeAttributes "autocorrect"

autocapitalize_ :: Text -> Attributes
autocapitalize_ = makeAttributes "autocapitalize"

-- Standard WAI-ARIA attributes for accessibility purpose
ariaLabel_ :: Text -> Attributes
ariaLabel_ = makeAttributes "aria-label"

ariaLabelledby_ :: Text -> Attributes
ariaLabelledby_ = makeAttributes "aria-labelledby"

ariaHidden :: Text -> Attributes
ariaHidden = makeAttributes "aria-hidden"

-- | @datalist@ element
dataText_ :: Text -> Attributes
dataText_ = makeAttributes "data-text"

xData_ :: Text -> Attributes
xData_ = makeAttributes "x-data"

-- | x-on
-- Listen for browser events on an element
xOn_
  :: Text
  -- ^ Event name
  -> Text
  -> Attributes
xOn_ event = makeAttributes ("x-on:" <> event)

-- | x-text
-- Set the text content of an element to the result of a given expression.
xText_ :: Text -> Attributes
xText_ = makeAttributes "x-text"

-- | x-html
-- Set the text content of an element to the result of a given expression.
xHtml_ :: Text -> Attributes
xHtml_ = makeAttributes "x-html"

-- | x-bind
-- Dynamically set HTML attributes on an element
xBind_
  :: Text
  -- ^ Attribute name
  -> Text
  -> Attributes
xBind_ attr = makeAttributes ("x-bind:" <> attr)

-- | x-model
-- Synchronize a piece of data with an input element
xModel_
  :: [Text]
  -- ^ List of x-model modifiers
  -> Text
  -> Attributes
xModel_ mods = case mods of
  [] -> makeAttributes "x-model"
  _ -> makeAttributes ("x-model." <> Text.intercalate "." mods)

-- | x-for
-- Create DOM elements by iterating through a list
xFor_
  :: Text
  -> Attributes
xFor_ = makeAttributes "x-for"

key_
  :: Text
  -> Attributes
key_ = makeAttributes ":key"

popover_
  :: Text
  -> Attributes
popover_ = makeAttributes "popover"

popovertarget_
  :: Text
  -> Attributes
popovertarget_ = makeAttributes "popovertarget"

interestfor_
  :: Text
  -> Attributes
interestfor_ = makeAttributes "interestfor"
