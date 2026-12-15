-- | Factorization diagrams, after Brent Yorgey's `Diagrams.TwoD.Factorization`
-- | in diagrams-contrib.
-- |
-- | A number is drawn by folding its prime factors, largest innermost, over a
-- | single dot. Each odd prime `p` arranges `p` rotated copies of the diagram
-- | so far on a ring, over a `p`-gon whose vertices are the copies' centres.
-- | The factor 2 is the exception: its two copies sit side by side (or one
-- | above the other, whichever keeps the result closer to square).
-- |
-- | The polygon is coloured by the prime's decimal digits, one colour per
-- | digit, read clockwise from twelve o'clock: 7 is a single colour, 13 is half
-- | one colour and half another. This reproduces Yorgey's rule that primes up
-- | to 11 get a single colour, and names every larger prime on its polygon.
module Diagrams.TwoD.Factorization
  ( -- * Factorization
    factors
  , primeFactors
  , isPrime

  -- * Style
  , FactorStyle
  , defaultFactorStyle
  , defaultDigitColours
  , digitColours

  -- * Diagram construction
  , factorDiagram
  , factorDiagramWith
  , factorDiagram'
  , factorDiagramFrom
  , primeLayout

  -- * Grid display
  , fdGrid
  , fdGridList
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (fold, foldr, sum)
import Data.Int (toNumber)
import Data.Maybe (fromMaybe)
import Data.Number (pi, cos, sin, sqrt)
import Data.Tuple (Tuple(..), uncurry)
import Data.String.CodeUnits (toCharArray)
import Data.Char (toCharCode)

import Linear.V2 (V2(..))

import Diagrams.TwoD.Diagram (Diagram2D, fromShape, rotateD, translateD, fillColor, strokeColor, strokeWidth, width, height)
import Diagrams.TwoD.Shapes (circle, polyline, square)
import Diagrams.TwoD.Combinators (centerXY, ensquare, gridWithSep, hsep, vsep)

-- Factorization -------------------------------------------

-- | Prime factorization by trial division: the prime factors in ascending
-- | order, with repetition. `factors 12 == [2, 2, 3]`; `factors 1 == []`.
factors :: Int -> Array Int
factors n = go n 2 []
  where
  go m d acc
    | m < 2 = acc
    | d * d > m = Array.snoc acc m
    | m `mod` d == 0 = go (m / d) d (Array.snoc acc d)
    | otherwise = go m (d + 1) acc

-- | The distinct prime factors, ascending.
primeFactors :: Int -> Array Int
primeFactors = Array.nub <<< factors

isPrime :: Int -> Boolean
isPrime n = factors n == [ n ]

-- Style ---------------------------------------------------

-- | How a factorization diagram is drawn.
-- |
-- | `digitColours` has one colour per decimal digit, indexed 0–9.
-- | `lineWidth` is the polygons' stroke, in output pixels.
type FactorStyle =
  { digitColours :: Array String
  , dotColour :: String
  , lineWidth :: Number
  }

-- | Digits 1–8 follow the resistor colour code (brown, red, orange, yellow,
-- | green, blue, violet, grey); black, the code's 0, and white, its 9, would
-- | vanish against the dots and the paper, so 0 is teal and 9 is pink.
defaultDigitColours :: Array String
defaultDigitColours =
  [ "#1aa6b7" -- 0 teal
  , "#8c5a2e" -- 1 brown
  , "#d62f2f" -- 2 red
  , "#f07f13" -- 3 orange
  , "#e6b400" -- 4 yellow
  , "#2f9e55" -- 5 green
  , "#2368c4" -- 6 blue
  , "#7f3fb8" -- 7 violet
  , "#7d8590" -- 8 grey
  , "#dd5c9e" -- 9 pink
  ]

defaultFactorStyle :: FactorStyle
defaultFactorStyle =
  { digitColours: defaultDigitColours
  , dotColour: "#1c1c1c"
  , lineWidth: 1.5
  }

-- | The colours a prime's polygon is drawn in, one per decimal digit.
digitColours :: FactorStyle -> Int -> Array String
digitColours style p = map colour (toCharArray (show p))
  where
  colour ch = fromMaybe "black" (Array.index style.digitColours (toCharCode ch - toCharCode '0'))

-- Diagram construction ------------------------------------

tau :: Number
tau = 2.0 * pi

-- | Lay out copies of a diagram for one prime factor.
primeLayout :: FactorStyle -> Int -> Diagram2D -> Diagram2D
primeLayout style p d
  | p < 2 = d
  | p == 2 =
      if width d > height d then centerXY (vsep (height d / 3.0) [ d, d ])
      else centerXY (hsep (width d / 3.0) [ d, d ])
  | otherwise =
      let
        n = toNumber p
        w = max (width d) (height d)
        -- adjacent copies are 1.5 w apart, centre to centre
        r = w * 0.75 / sin (tau / (2.0 * n))
        copies = fold $ Array.range 0 (p - 1) <#> \i ->
          rotateD (tau * toNumber i / n) (translateD (V2 0.0 r) d)
        -- the p-gon through the copies' centres, clockwise from the top
        vertex i = let theta = pi / 2.0 - tau * toNumber i / n in V2 (r * cos theta) (r * sin theta)
      in
        copies <> colourBars style p (map vertex (Array.range 0 p))

-- | Stroke a closed loop (first point repeated last) in the prime's digit
-- | colours, cut into equal lengths, one per digit, in reading order.
colourBars :: FactorStyle -> Int -> Array (V2 Number) -> Diagram2D
colourBars style p loop = fold (Array.mapWithIndex piece colours)
  where
  colours = digitColours style p
  k = toNumber (Array.length colours)
  segments = Array.zip loop (Array.drop 1 loop)
  lengths = map (uncurry distance) segments
  total = sum lengths
  ends = Array.scanl (+) 0.0 lengths
  -- each segment with the arc lengths at which it begins and ends
  spans = Array.zipWith (\(Tuple a b) (Tuple s0 s1) -> { a, b, s0, s1 }) segments (Array.zip (Array.cons 0.0 ends) ends)

  piece i colour =
    strokeColor colour $ strokeWidth style.lineWidth $ fromShape $ polyline $
      slice (total * toNumber i / k) (total * toNumber (i + 1) / k)

  -- the part of the loop between arc lengths lo and hi
  slice lo hi = spans # Array.concatMap \{ a, b, s0, s1 } ->
    if s1 <= lo || s0 >= hi then []
    else [ along a b ((max lo s0 - s0) / (s1 - s0)), along a b ((min hi s1 - s0) / (s1 - s0)) ]

  distance (V2 ax ay) (V2 bx by) = sqrt ((bx - ax) * (bx - ax) + (by - ay) * (by - ay))
  along (V2 ax ay) (V2 bx by) t = V2 (ax + t * (bx - ax)) (ay + t * (by - ay))

-- | The base of every diagram: a single dot.
dot :: FactorStyle -> Diagram2D
dot style = fillColor style.dotColour $ strokeWidth 0.0 $ fromShape (circle 1.0)

-- | The factorization diagram of a positive integer, in the default style.
factorDiagram :: Int -> Diagram2D
factorDiagram = factorDiagramWith defaultFactorStyle

factorDiagramWith :: FactorStyle -> Int -> Diagram2D
factorDiagramWith style n
  | n < 1 = mempty
  | otherwise = factorDiagramFrom style (factors n)

-- | The diagram for an explicit list of factors, outermost first (as Haskell's
-- | `factorDiagram'`). `factorDiagram' [3, 2]` is three pairs; `[2, 3]` is
-- | two triangles.
factorDiagram' :: Array Int -> Diagram2D
factorDiagram' = factorDiagramFrom defaultFactorStyle

-- | `factorDiagram'` in a given style.
factorDiagramFrom :: FactorStyle -> Array Int -> Diagram2D
factorDiagramFrom style = centerXY <<< foldr (primeLayout style) (dot style)

-- Grid display --------------------------------------------

-- | The diagrams for 1 … n², in rows of n, each fitted to a unit cell.
fdGrid :: Int -> Array (Array Diagram2D)
fdGrid n = Array.range 0 (n - 1) <#> \row ->
  Array.range 1 n <#> \col -> cell (factorDiagram (row * n + col))
  where
  -- an invisible unit square fixes every cell's envelope to the same size
  cell d = ensquare 0.08 d <> (strokeWidth 0.0 $ fillColor "none" $ strokeColor "none" $ fromShape (square 1.0))

-- | One diagram of 1 … n² laid out as an n × n grid.
fdGridList :: Int -> Diagram2D
fdGridList n = gridWithSep 0.0 0.0 (fdGrid n)
