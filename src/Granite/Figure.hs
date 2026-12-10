{-# LANGUAGE Strict #-}

module Granite.Figure (
    Figure (..),
    single,
    hconcat,
    vconcat,
    beside,
    above,
    figureToScene,
    renderFigureSvg,
    renderFigureTerminal,
) where

import Data.Text (Text)

import Granite.Render.Pipeline (chartToScene)
import Granite.Render.Scene (
    Mark (MTranslate),
    Scene (..),
    pxPerChar,
    pxPerLine,
 )
import Granite.Render.Svg qualified as Svg
import Granite.Render.Terminal qualified as Terminal
import Granite.Spec (Chart (chartSize), Size (SizeResponsive))

-- | A chart, or charts laid out left to right or top to bottom.
data Figure
    = Single Chart
    | Beside [Figure]
    | Above [Figure]
    deriving (Eq, Show)

-- | A figure holding one chart.
single :: Chart -> Figure
single = Single

-- | Lay figures out left to right, top-aligned.
hconcat :: [Figure] -> Figure
hconcat [f] = f
hconcat fs = Beside (concatMap flat fs)
  where
    flat (Beside gs) = gs
    flat g = [g]

-- | Stack figures top to bottom, left-aligned.
vconcat :: [Figure] -> Figure
vconcat [f] = f
vconcat fs = Above (concatMap flat fs)
  where
    flat (Above gs) = gs
    flat g = [g]

infixl 6 `beside`
infixl 5 `above`

-- | Put the second figure to the right of the first.
beside :: Figure -> Figure -> Figure
beside a b = hconcat [a, b]

-- | Put the first figure over the second; binds looser than 'beside'.
above :: Figure -> Figure -> Figure
above a b = vconcat [a, b]

{- | Lay the figure out as one scene. Offsets and gaps are whole terminal
cells, so the terminal backend draws every chart on its own character grid.
-}
figureToScene :: Figure -> Scene
figureToScene fig = case fig of
    Single c -> chartToScene c
    Beside fs ->
        let scenes = map figureToScene fs
            xs = offsets pxPerChar gapX (map sceneWidth scenes)
         in Scene
                { sceneWidth = extent pxPerChar gapX (map sceneWidth scenes)
                , sceneHeight = maximum (0 : map sceneHeight scenes)
                , sceneMarks = [MTranslate x 0 (sceneMarks s) | (x, s) <- zip xs scenes]
                }
    Above fs ->
        let scenes = map figureToScene fs
            ys = offsets pxPerLine gapY (map sceneHeight scenes)
         in Scene
                { sceneWidth = maximum (0 : map sceneWidth scenes)
                , sceneHeight = extent pxPerLine gapY (map sceneHeight scenes)
                , sceneMarks = [MTranslate 0 y (sceneMarks s) | (y, s) <- zip ys scenes]
                }

-- | Space between neighbouring charts: two character cells across, one line down.
gapX, gapY :: Double
gapX = 2 * pxPerChar
gapY = pxPerLine

-- | Where each part starts when parts of these lengths follow one another.
offsets :: Double -> Double -> [Double] -> [Double]
offsets step gap = scanl (\acc len -> acc + snapUp step len + gap) 0

-- | Total length of parts laid end to end with a gap between each pair.
extent :: Double -> Double -> [Double] -> Double
extent _ _ [] = 0
extent step gap lens = sum (map (snapUp step) lens) + gap * fromIntegral (length lens - 1)

-- | Round up to a whole number of steps.
snapUp :: Double -> Double -> Double
snapUp step v = step * fromIntegral (ceiling (v / step) :: Int)

{- | SVG for the figure. It scales to its container when every chart in it
asked for responsive sizing, and has fixed pixel dimensions otherwise.
-}
renderFigureSvg :: Figure -> Text
renderFigureSvg fig
    | all isResponsive (charts fig) = Svg.renderSceneResponsive scene
    | otherwise = Svg.renderScene scene
  where
    scene = figureToScene fig
    isResponsive c = case chartSize c of
        SizeResponsive _ -> True
        _ -> False

-- | The figure drawn with Unicode and ANSI colour for a terminal.
renderFigureTerminal :: Figure -> Text
renderFigureTerminal = Terminal.renderScene . figureToScene

charts :: Figure -> [Chart]
charts fig = case fig of
    Single c -> [c]
    Beside fs -> concatMap charts fs
    Above fs -> concatMap charts fs
