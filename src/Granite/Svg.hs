{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict #-}

{- |
Module      : Granite.Svg
Copyright   : (c) 2025
License     : MIT
Maintainer  : mschavinda@gmail.com

SVG plotting backend that mirrors the API of "Granite". Each chart
function returns a self-contained SVG document as 'Text'.
-}
module Granite.Svg (
    Plot (..),
    defPlot,
    LegendPos (..),
    Color (..),
    AxisEnv (..),
    LabelFormatter,
    Bins (..),
    bins,
    series,
    scatter,
    lineGraph,
    bars,
    stackedBars,
    histogram,
    pie,
    heatmap,
    boxPlot,
    area,
    ribbon,
    density,
    errorBars,
    funnel,
    polarLine,
    waterfall,
    distPlot,
    gauss,
) where

import Data.Text (Text)
import Granite.Color (Color (..))
import Granite.Internal.LegacyChart qualified as LC
import Granite.Internal.Svg.Basic (bars, histogram, lineGraph, scatter, stackedBars)
import Granite.Internal.Svg.Charts (boxPlot, gauss, heatmap, pie)
import Granite.Internal.Types (
    AxisEnv (..),
    Bins (..),
    LabelFormatter,
    LegendPos (..),
    Plot (..),
    bins,
    defPlot,
    series,
 )
import Granite.Render.Pipeline (renderChartSvg)

area :: [(Text, [(Double, Double)])] -> Plot -> Text
area sers cfg =
    renderChartSvg $
        LC.areaChart sers (widthChars cfg) (heightChars cfg) (plotTitle cfg)

ribbon :: [(Text, [(Double, Double, Double)])] -> Plot -> Text
ribbon sers cfg =
    renderChartSvg $
        LC.ribbonChart sers (widthChars cfg) (heightChars cfg) (plotTitle cfg)

density :: [(Text, [Double])] -> Plot -> Text
density sers cfg =
    renderChartSvg $
        LC.densityChart sers (widthChars cfg) (heightChars cfg) (plotTitle cfg)

errorBars :: [(Text, [(Double, Double, Double, Double)])] -> Plot -> Text
errorBars sers cfg =
    renderChartSvg $
        LC.errorBarsChart sers (widthChars cfg) (heightChars cfg) (plotTitle cfg)

funnel :: [(Text, Double)] -> Plot -> Text
funnel stages cfg =
    renderChartSvg $
        LC.funnelChart stages (widthChars cfg) (heightChars cfg) (plotTitle cfg)

polarLine :: [(Text, [(Double, Double)])] -> Plot -> Text
polarLine sers cfg =
    renderChartSvg $
        LC.polarLineChart sers (widthChars cfg) (heightChars cfg) (plotTitle cfg)

waterfall :: [(Text, Double, Double)] -> Plot -> Text
waterfall rows cfg =
    renderChartSvg $
        LC.waterfallChart rows (widthChars cfg) (heightChars cfg) (plotTitle cfg)

distPlot :: [(Text, [Double])] -> Plot -> Text
distPlot sers cfg =
    renderChartSvg $
        LC.distPlotChart sers (widthChars cfg) (heightChars cfg) (plotTitle cfg)

