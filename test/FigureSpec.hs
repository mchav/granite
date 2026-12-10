{-# LANGUAGE OverloadedStrings #-}

module FigureSpec (spec) where

import Data.Text qualified as Text
import Test.Hspec

import Granite.Chart (scatterChart)
import Granite.Color (Color (..))
import Granite.Figure
import Granite.Render.Scene
import Granite.Render.Terminal qualified as Terminal
import Granite.Spec (Chart (..), Size (..))

titled :: Text.Text -> Chart
titled t = scatterChart [("s", [(0, 0), (1, 1), (2, 4)])] (Just t)

-- A default chart is 60 x 20 cells, so 600 x 320 logical pixels.
a, b, c :: Figure
a = single (titled "Alpha")
b = single (titled "Beta")
c = single (titled "Gamma")

translations :: Scene -> [(Double, Double)]
translations s = [(dx, dy) | MTranslate dx dy _ <- sceneMarks s]

-- The terminal row that contains a piece of text, if any.
rowOf :: Text.Text -> Text.Text -> Maybe Int
rowOf needle out =
    case [i | (i, l) <- zip [0 ..] (Text.lines out), needle `Text.isInfixOf` l] of
        (i : _) -> Just i
        [] -> Nothing

spec :: Spec
spec = describe "Granite.Figure" $ do
    describe "construction" $ do
        it "flattens chains of the same direction" $ do
            (a `beside` b `beside` c) `shouldBe` Beside [a, b, c]
            (a `above` b `above` c) `shouldBe` Above [a, b, c]

        it "above binds looser than beside" $
            (a `beside` b `above` c) `shouldBe` Above [Beside [a, b], c]

        it "a single-element concat is the element itself" $ do
            hconcat [a] `shouldBe` a
            vconcat [a] `shouldBe` a

    describe "layout" $ do
        it "places charts left to right with a two-cell gap" $ do
            let s = figureToScene (a `beside` b)
            translations s `shouldBe` [(0, 0), (620, 0)]
            sceneWidth s `shouldBe` 1220
            sceneHeight s `shouldBe` 320

        it "stacks charts top to bottom with a one-line gap" $ do
            let s = figureToScene (a `above` b)
            translations s `shouldBe` [(0, 0), (0, 336)]
            sceneWidth s `shouldBe` 600
            sceneHeight s `shouldBe` 656

        it "snaps odd pixel sizes up to whole terminal cells" $ do
            let odd' = single (titled "Odd"){chartSize = SizePixels 605 100}
                s = figureToScene (odd' `beside` b)
            translations s `shouldBe` [(0, 0), (630, 0)]

        it "nests: a row above a chart" $ do
            let s = figureToScene (a `beside` b `above` c)
            translations s `shouldBe` [(0, 0), (0, 336)]
            sceneWidth s `shouldBe` 1220

    describe "SVG" $ do
        it "draws every chart inside a translated group" $ do
            let svg = renderFigureSvg (a `beside` b)
            svg `shouldSatisfy` Text.isInfixOf "viewBox=\"0 0 1220 320\""
            svg `shouldSatisfy` Text.isInfixOf "transform=\"translate(620,0)\""
            mapM_ (\t -> svg `shouldSatisfy` Text.isInfixOf t) ["Alpha", "Beta"]

        it "is responsive only when every chart asked to be" $ do
            let r t = single (titled t){chartSize = SizeResponsive 1.5}
            renderFigureSvg (r "x" `beside` r "y")
                `shouldSatisfy` Text.isInfixOf "preserveAspectRatio"
            renderFigureSvg (r "x" `beside` b)
                `shouldNotSatisfy` Text.isInfixOf "preserveAspectRatio"

    describe "terminal" $ do
        it "puts side-by-side titles on the same row" $ do
            let out = renderFigureTerminal (a `beside` b)
            rowOf "Alpha" out `shouldBe` rowOf "Beta" out
            rowOf "Alpha" out `shouldNotBe` Nothing

        it "puts stacked titles on different rows" $ do
            let out = renderFigureTerminal (a `above` b)
            fmap (> 20) (rowOf "Beta" out) `shouldBe` Just True
            fmap (< 20) (rowOf "Alpha" out) `shouldBe` Just True

        it "draws a translated mark where an untranslated one would be" $ do
            let mk = Scene 100 64 . pure
                rect = MRect (Rect 0 0 20 16) defaultStyle{styleFill = Just BrightBlue}
                moved = MRect (Rect 30 32 20 16) defaultStyle{styleFill = Just BrightBlue}
            Terminal.renderScene (mk (MTranslate 30 32 [rect]))
                `shouldBe` Terminal.renderScene (mk moved)
