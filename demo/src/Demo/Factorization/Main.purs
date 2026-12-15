-- | The factorization-diagrams page: one number drawn large, with the steps
-- | that build it, beside a page of a hundred numbers to choose from.
-- |
-- | Every picture is a `Diagram2D` rendered to an SVG string by
-- | purescript-diagrams. The FFI only puts strings into the page and reports
-- | clicks, keys and the URL hash.
module Demo.Factorization.Main where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Foldable (foldMap, intercalate, product)
import Data.Int (fromString)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (singleton, toCharArray)
import Data.String.Common (trim)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn1, EffectFn2, mkEffectFn1, runEffectFn1, runEffectFn2)

import Diagrams.Backend.SVG (defaultSVGOptions, renderSVGWith)
import Diagrams.TwoD.Factorization (defaultDigitColours, defaultFactorStyle, digitColours, factorDiagramFrom, factors, isPrime)

-- FFI -----------------------------------------------------

foreign import setHTML :: EffectFn2 String String Unit
-- | Clicks on any element carrying the named data attribute, with its value.
foreign import onDataClick :: EffectFn2 String (EffectFn1 Int Unit) Unit
-- | Arrow keys outside text fields, as a step: ±1 across, ±10 down and up.
foreign import onArrowKey :: EffectFn1 (EffectFn1 Int Unit) Unit
foreign import onNumberEntered :: EffectFn1 (EffectFn1 String Unit) Unit
foreign import onHashChange :: EffectFn1 (EffectFn1 String Unit) Unit
foreign import readHash :: Effect String
foreign import writeHash :: EffectFn1 String Unit

-- Model ---------------------------------------------------

type State = { focus :: Int, page :: Int }

-- | The largest number the page will draw.
limit :: Int
limit = 9999

pageSize :: Int
pageSize = 100

lastPage :: Int
lastPage = (limit - 1) / pageSize

pageOf :: Int -> Int
pageOf n = (n - 1) / pageSize

-- Pictures ------------------------------------------------

-- | A square SVG of the diagram for a list of factors, outermost first.
picture :: Number -> Number -> Array Int -> String
picture size lineWidth fs =
  renderSVGWith (defaultSVGOptions { width = size, height = size, padding = 0.05 })
    (factorDiagramFrom (defaultFactorStyle { lineWidth = lineWidth }) fs)

-- Text ----------------------------------------------------

-- | A prime written in its own digit colours; 2 draws no polygon, so it
-- | stays in ink.
primeHTML :: Int -> String
primeHTML 2 = "<span class=\"p\">2</span>"
primeHTML p =
  "<span class=\"p\">"
    <> foldMap (\(Tuple ch colour) -> "<span style=\"color:" <> colour <> "\">" <> singleton ch <> "</span>")
         (Array.zip (toCharArray (show p)) (digitColours defaultFactorStyle p))
    <> "</span>"

superscript :: Int -> String
superscript k = if k == 1 then "" else "<sup>" <> show k <> "</sup>"

-- | `2³ × 3² × 5`
factorisationHTML :: Int -> String
factorisationHTML n
  | n == 1 = "<span class=\"note\">the unit: no prime factors, one dot</span>"
  | isPrime n = primeHTML n <> " <span class=\"note\">prime</span>"
  | otherwise =
      intercalate " <span class=\"times\">×</span> " $
        Array.group (factors n) <#> \g -> primeHTML (NonEmpty.head g) <> superscript (NonEmpty.length g)

caption :: Int -> String
caption n
  | n == 1 = "Every diagram starts from a single dot."
  | isPrime n && n > 2 =
      show n <> " copies of a dot around a " <> show n <> "-gon. The polygon is coloured by the prime's digits, read clockwise from the top."
  | n == 2 = "Two dots side by side. The factor 2 is the one prime drawn without a polygon."
  | otherwise =
      "Read from the inside out: the largest prime is the innermost ring, and every smaller factor arranges copies of what is inside it."

-- | The fold, step by step: a dot, then one prime at a time from the inside.
stepsHTML :: Int -> String
stepsHTML n =
  let
    fs = factors n
    k = Array.length fs
    step i =
      let inner = Array.drop (k - i) fs
          label = if i == 0 then "1" else "×" <> show (fromMaybe 1 (Array.head inner)) <> " = " <> show (product inner)
      in "<figure class=\"step\">" <> picture 96.0 1.0 inner <> "<figcaption>" <> label <> "</figcaption></figure>"
  in
    if k < 2 then "" else foldMap step (Array.range 0 k)

renderFocus :: Int -> Effect Unit
renderFocus n = do
  set "focus-figure" (picture 640.0 2.5 (factors n))
  set "focus-number" (show n)
  set "focus-factors" (factorisationHTML n)
  set "focus-caption" (caption n)
  set "focus-steps" (stepsHTML n)

renderGrid :: State -> Effect Unit
renderGrid { focus, page } = do
  let first = page * pageSize + 1
      final = min limit (first + pageSize - 1)
      cell n =
        "<button class=\"cell" <> (if n == focus then " selected" else "") <> (if isPrime n then " prime" else "")
          <> "\" data-n=\"" <> show n <> "\" aria-label=\"" <> show n <> "\">"
          <> picture 120.0 1.1 (factors n)
          <> "<span class=\"label\">" <> show n <> "</span></button>"
  set "grid" (foldMap cell (Array.range first final))
  set "page-label" (show first <> "–" <> show final)
  set "page-prev" (pagerButton (page - 1) "←")
  set "page-next" (pagerButton (page + 1) "→")
  where
  pagerButton p arrow
    | p < 0 || p > lastPage = "<span class=\"pager-off\">" <> arrow <> "</span>"
    | otherwise = "<button data-page=\"" <> show p <> "\" aria-label=\"page " <> show (p + 1) <> "\">" <> arrow <> "</button>"

renderLegend :: Effect Unit
renderLegend =
  set "legend" $ intercalate "" $ Array.mapWithIndex
    (\d colour -> "<div class=\"swatch\"><span class=\"chip\" style=\"background:" <> colour <> "\"></span>" <> show d <> "</div>")
    defaultDigitColours

set :: String -> String -> Effect Unit
set = runEffectFn2 setHTML

-- Wiring --------------------------------------------------

focusOn :: Ref State -> Int -> Effect Unit
focusOn ref n = do
  let n' = clamp 1 limit n
  state <- Ref.modify (\s -> s { focus = n', page = pageOf n' }) ref
  renderFocus n'
  renderGrid state
  runEffectFn1 writeHash (show n')

showPage :: Ref State -> Int -> Effect Unit
showPage ref p = do
  state <- Ref.modify (_ { page = clamp 0 lastPage p }) ref
  renderGrid state

parse :: String -> Maybe Int
parse = fromString <<< trim

main :: Effect Unit
main = do
  hash <- readHash
  let start = clamp 1 limit (fromMaybe 360 (parse hash))
  ref <- Ref.new { focus: start, page: pageOf start }
  renderLegend
  focusOn ref start
  runEffectFn2 onDataClick "n" (mkEffectFn1 (focusOn ref))
  runEffectFn2 onDataClick "page" (mkEffectFn1 (showPage ref))
  runEffectFn1 onArrowKey $ mkEffectFn1 \delta -> do
    { focus } <- Ref.read ref
    focusOn ref (focus + delta)
  runEffectFn1 onNumberEntered $ mkEffectFn1 \text ->
    case parse text of
      Just n -> focusOn ref n
      Nothing -> pure unit
  runEffectFn1 onHashChange $ mkEffectFn1 \text -> do
    { focus } <- Ref.read ref
    case parse text of
      Just n | n /= focus -> focusOn ref n
      _ -> pure unit
