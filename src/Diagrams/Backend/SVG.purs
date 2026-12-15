-- | SVG backend for diagrams.
-- |
-- | Renders a `Diagram2D` to an SVG string. The renderer walks the diagram
-- | tree carrying the full accumulated affine transformation (rotation,
-- | scale, reflection, shear and translation), composed with the viewport
-- | mapping, and emits every primitive in output coordinates.
-- |
-- | Composition order follows Haskell diagrams: in `d1 <> d2`, `d1` is drawn
-- | on top of `d2`.
-- |
-- | Stroke widths are in output pixels and are not affected by the
-- | diagram's own transformations (Haskell diagrams' "normalized/output"
-- | measure), so a deeply nested shape keeps a legible line.
module Diagrams.Backend.SVG
  ( renderSVG
  , renderSVGWith
  , SVGOptions
  , defaultSVGOptions
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, intercalate)
import Data.List as List
import Data.Maybe (fromMaybe)
import Data.Number (abs, sqrt)
import Data.Number.Format (toStringWith, fixed)

import Linear.V2 (V2(..))

import Diagrams.TwoD.Diagram (Diagram2D(..), envelope)
import Diagrams.TwoD.Shapes (Shape2D(..))
import Diagrams.TwoD.Style (Style, mergeStyles)
import Diagrams.TwoD.Types (unitX, unitY, unit_X, unit_Y)
import Diagrams.Core.Transform (transl, apply)
import Diagrams.TwoD.Transform (T2)

-- | Options for SVG rendering.
-- |
-- | `padding` is the fraction of the viewport left empty around the diagram
-- | on each side (0.05 leaves 5% on every edge).
type SVGOptions =
  { width :: Number
  , height :: Number
  , padding :: Number
  , strokeColor :: String
  , strokeWidth :: Number
  , fillColor :: String
  , fillOpacity :: Number
  }

-- | Default SVG rendering options.
defaultSVGOptions :: SVGOptions
defaultSVGOptions =
  { width: 400.0
  , height: 400.0
  , padding: 0.05
  , strokeColor: "black"
  , strokeWidth: 1.0
  , fillColor: "none"
  , fillOpacity: 1.0
  }

optionsToStyle :: SVGOptions -> Style
optionsToStyle opts =
  { fill: pure opts.fillColor
  , stroke: pure opts.strokeColor
  , strokeWidth: pure opts.strokeWidth
  , fillOpacity: pure opts.fillOpacity
  }

-- | An affine map in SVG's own form: (x, y) ↦ (a x + c y + e, b x + d y + f).
type Affine = { a :: Number, b :: Number, c :: Number, d :: Number, e :: Number, f :: Number }

-- | `compose m t` applies `t` first, then `m`.
compose :: Affine -> Affine -> Affine
compose m t =
  { a: m.a * t.a + m.c * t.b
  , b: m.b * t.a + m.d * t.b
  , c: m.a * t.c + m.c * t.d
  , d: m.b * t.c + m.d * t.d
  , e: m.a * t.e + m.c * t.f + m.e
  , f: m.b * t.e + m.d * t.f + m.f
  }

fromT2 :: T2 Number -> Affine
fromT2 t =
  let V2 a b = apply t unitX
      V2 c d = apply t unitY
      V2 e f = transl t
  in { a, b, c, d, e, f }

applyAffine :: Affine -> V2 Number -> V2 Number
applyAffine m (V2 x y) = V2 (m.a * x + m.c * y + m.e) (m.b * x + m.d * y + m.f)

-- | The uniform scale factor of a similarity (rotation, uniform scale,
-- | reflection), or the geometric mean of the axis scales otherwise.
meanScale :: Affine -> Number
meanScale m = sqrt (abs (m.a * m.d - m.b * m.c))

-- | Does the linear part keep circles circular?
isSimilarity :: Affine -> Boolean
isSimilarity m =
  let colX = m.a * m.a + m.b * m.b
      colY = m.c * m.c + m.d * m.d
      tol = 1.0e-9 * max 1.0 (colX + colY)
  in abs (m.a * m.c + m.b * m.d) <= tol && abs (colX - colY) <= tol

-- | Does the linear part keep axis-aligned rectangles axis-aligned?
isAxisAligned :: Affine -> Boolean
isAxisAligned m = abs m.b < 1.0e-9 && abs m.c < 1.0e-9

-- | Render a diagram to an SVG string with default options.
renderSVG :: Diagram2D -> String
renderSVG = renderSVGWith defaultSVGOptions

-- | Render a diagram to an SVG string with custom options.
-- |
-- | The diagram is scaled uniformly to fit the viewport (less padding) and
-- | centred on its envelope.
renderSVGWith :: SVGOptions -> Diagram2D -> String
renderSVGWith opts diagram =
  let extentPosX = fromMaybe 0.0 (envelope unitX diagram)
      extentNegX = fromMaybe 0.0 (envelope unit_X diagram)
      extentPosY = fromMaybe 0.0 (envelope unitY diagram)
      extentNegY = fromMaybe 0.0 (envelope unit_Y diagram)
      diagramW = extentPosX + extentNegX
      diagramH = extentPosY + extentNegY
      usable = 1.0 - 2.0 * opts.padding
      s = min (opts.width * usable / max 1.0e-9 diagramW) (opts.height * usable / max 1.0e-9 diagramH)
      -- centre of the envelope in diagram coordinates
      midX = (extentPosX - extentNegX) / 2.0
      midY = (extentPosY - extentNegY) / 2.0
      viewport =
        { a: s, b: 0.0, c: 0.0, d: negate s
        , e: opts.width / 2.0 - s * midX
        , f: opts.height / 2.0 + s * midY
        }
  in svgHeader opts <> renderDiagram (optionsToStyle opts) viewport diagram <> svgFooter

svgHeader :: SVGOptions -> String
svgHeader opts =
  "<svg xmlns=\"http://www.w3.org/2000/svg\" "
    <> "width=\"" <> num opts.width <> "\" "
    <> "height=\"" <> num opts.height <> "\" "
    <> "viewBox=\"0 0 " <> num opts.width <> " " <> num opts.height <> "\">\n"

svgFooter :: String
svgFooter = "</svg>\n"

-- | Render a diagram, carrying the accumulated style and transformation.
-- | A `Compose` list is drawn last-first, so its first element ends up on top.
renderDiagram :: Style -> Affine -> Diagram2D -> String
renderDiagram style m = case _ of
  Empty -> ""
  Prim shape -> renderShape style m shape
  Transformed t d -> renderDiagram style (compose m (fromT2 t)) d
  Compose ds -> foldMap (renderDiagram style m) (List.reverse ds)
  Styled childStyle d -> renderDiagram (mergeStyles style childStyle) m d

renderShape :: Style -> Affine -> Shape2D -> String
renderShape style m = case _ of
  Circle r
    | isSimilarity m ->
        let V2 x y = applyAffine m (V2 0.0 0.0)
        in element "circle"
             [ attr "cx" x, attr "cy" y, attr "r" (r * meanScale m) ]
             (styleAttrs style)
    | otherwise ->
        element "circle"
          [ attr "r" r, matrixAttr m ]
          (styleAttrs style <> " vector-effect=\"non-scaling-stroke\"")

  Rectangle w h ->
    let corners = [ V2 (-w / 2.0) (-h / 2.0), V2 (w / 2.0) (-h / 2.0), V2 (w / 2.0) (h / 2.0), V2 (-w / 2.0) (h / 2.0) ]
    in
      if isAxisAligned m then
        let V2 x0 y0 = applyAffine m (V2 (-w / 2.0) (-h / 2.0))
            V2 x1 y1 = applyAffine m (V2 (w / 2.0) (h / 2.0))
        in element "rect"
             [ attr "x" (min x0 x1), attr "y" (min y0 y1)
             , attr "width" (abs (x1 - x0)), attr "height" (abs (y1 - y0))
             ]
             (styleAttrs style)
      else element "polygon" [ pointsAttr (map (applyAffine m) corners) ] (styleAttrs style)

  LineSegment v ->
    let V2 x1 y1 = applyAffine m (map (_ * -0.5) v)
        V2 x2 y2 = applyAffine m (map (_ * 0.5) v)
    in element "line" [ attr "x1" x1, attr "y1" y1, attr "x2" x2, attr "y2" y2 ] (lineStyleAttrs style)

  Polygon vertices ->
    element "polygon" [ pointsAttr (map (applyAffine m) vertices) ] (styleAttrs style)

  Polyline vertices ->
    element "polyline" [ pointsAttr (map (applyAffine m) vertices) ]
      (lineStyleAttrs style <> " fill=\"none\" stroke-linecap=\"round\" stroke-linejoin=\"round\"")

element :: String -> Array String -> String -> String
element name attrs style = "  <" <> name <> " " <> intercalate " " attrs <> " " <> style <> "/>\n"

attr :: String -> Number -> String
attr name n = name <> "=\"" <> num n <> "\""

pointsAttr :: Array (V2 Number) -> String
pointsAttr ps = "points=\"" <> intercalate " " (Array.fromFoldable (map (\(V2 x y) -> num x <> "," <> num y) ps)) <> "\""

matrixAttr :: Affine -> String
matrixAttr m =
  "transform=\"matrix(" <> intercalate " " (map (toStringWith (fixed 6)) [ m.a, m.b, m.c, m.d, m.e, m.f ]) <> ")\""

styleAttrs :: Style -> String
styleAttrs style =
  "stroke=\"" <> fromMaybe "black" style.stroke <> "\" "
    <> "stroke-width=\"" <> num (fromMaybe 1.0 style.strokeWidth) <> "\" "
    <> "fill=\"" <> fromMaybe "none" style.fill <> "\" "
    <> "fill-opacity=\"" <> num (fromMaybe 1.0 style.fillOpacity) <> "\""

lineStyleAttrs :: Style -> String
lineStyleAttrs style =
  "stroke=\"" <> fromMaybe "black" style.stroke <> "\" "
    <> "stroke-width=\"" <> num (fromMaybe 1.0 style.strokeWidth) <> "\""

num :: Number -> String
num = toStringWith (fixed 2)
