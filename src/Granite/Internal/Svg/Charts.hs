{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict #-}

module Granite.Internal.Svg.Charts (
    pie,
    heatmap,
    boxPlot,
    gauss,
) where

import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as T
import Granite.Color (colorHex)
import Granite.Internal.Svg.Common (Layout (..), drawCatAxes, drawLegend, drawTitle, heatColors, labelFontSize, mapX, mkLayout)
import Granite.Internal.Types (Plot (..))
import Granite.Internal.Util (clamp, eps, maximum', minimum', normalize, quartiles, showD)
import Granite.Render.Svg (attr, svgCircle, svgDoc, svgLine, svgPath, svgPolyline, svgRect, svgText)
import Numeric (showFFloat)

pie ::
    [(Text, Double)] ->
    Plot ->
    Text
pie parts0 cfg =
    let lay = mkLayout cfg
        parts = normalize parts0

        cxP = plotX lay + plotW lay / 2
        cyP = plotY lay + plotH lay / 2
        r = min (plotW lay / 2) (plotH lay / 2) * 0.85

        toAng p = p * 2 * pi
        wedgeAngles = scanl (\acc (_, p) -> acc + toAng p) 0 parts
        angles = zip wedgeAngles (drop 1 wedgeAngles)

        cols = cycle (colorPalette cfg)
        withP = zip3 (map fst parts) angles cols

        slices =
            T.concat
                [ let (a0, a1) = ang
                      x0 = cxP + r * cos a0
                      y0 = cyP - r * sin a0
                      x1 = cxP + r * cos a1
                      y1 = cyP - r * sin a1
                      largeArc = if a1 - a0 > pi then "1" else "0"
                      d =
                        "M "
                            <> showD cxP
                            <> " "
                            <> showD cyP
                            <> " L "
                            <> showD x0
                            <> " "
                            <> showD y0
                            <> " A "
                            <> showD r
                            <> " "
                            <> showD r
                            <> " 0 "
                            <> largeArc
                            <> " 0 "
                            <> showD x1
                            <> " "
                            <> showD y1
                            <> " Z"
                   in svgPath d (colorHex col) (attr "stroke" "white" <> attr "stroke-width" "2")
                | (_, ang, col) <- withP
                ]

        title = drawTitle cfg lay
        legend = drawLegend cfg lay [(n, col) | (n, _, col) <- withP]
     in svgDoc (svgW lay) (svgH lay) (title <> slices <> legend)

heatmap ::
    [[Double]] ->
    Plot ->
    Text
heatmap matrix cfg =
    let lay = mkLayout cfg
        rows = length matrix
        cols = case matrix of
            [] -> 0
            (r : _) -> length r

        allVals = concat matrix
        vmin = if null allVals then 0 else minimum' allVals
        vmax = if null allVals then 1 else maximum' allVals
        vrange = vmax - vmin

        nColors = length heatColors
        colorForVal v =
            if vrange < eps
                then heatColors !! (nColors `div` 2)
                else
                    let norm = clamp 0 1 ((v - vmin) / vrange)
                        idx = clamp 0 (nColors - 1) (floor (norm * fromIntegral (nColors - 1)))
                     in heatColors !! idx

        cellW = plotW lay / fromIntegral (max 1 cols)
        cellH = plotH lay / fromIntegral (max 1 rows)

        cells =
            T.concat
                [ T.concat
                    [ let cx = plotX lay + fromIntegral c * cellW
                          cy = plotY lay + fromIntegral r * cellH
                          dataRow = rows - 1 - r
                          v = (matrix !! dataRow) !! c
                       in svgRect cx cy cellW cellH (colorForVal v) ""
                    | c <- [0 .. cols - 1]
                    ]
                | r <- [0 .. rows - 1]
                ]

        colLabels =
            T.concat
                [ svgText
                    (plotX lay + (fromIntegral c + 0.5) * cellW)
                    (plotY lay + plotH lay + 16)
                    "middle"
                    "#555"
                    labelFontSize
                    (T.pack (show c))
                | c <- [0 .. cols - 1]
                ]
        rowLabels =
            T.concat
                [ svgText
                    (plotX lay - 8)
                    (plotY lay + (fromIntegral r + 0.5) * cellH + 4)
                    "end"
                    "#555"
                    labelFontSize
                    (T.pack (show (rows - 1 - r)))
                | r <- [0 .. rows - 1]
                ]

        border =
            svgRect
                (plotX lay)
                (plotY lay)
                (plotW lay)
                (plotH lay)
                "none"
                (attr "stroke" "#aaa" <> attr "stroke-width" "1")

        title = drawTitle cfg lay

        gradLegend =
            let gw = min 200 (plotW lay * 0.5)
                gh = 12
                gx = plotX lay + (plotW lay - gw) / 2
                gy = svgH lay - 22
                nSteps = 20 :: Int
                stepW = gw / fromIntegral nSteps
             in svgText
                    (gx - 5)
                    (gy + 10)
                    "end"
                    "#555"
                    labelFontSize
                    (T.pack (showFFloat (Just 2) vmin ""))
                    <> T.concat
                        [ let t = fromIntegral i / fromIntegral nSteps
                              v = vmin + t * vrange
                           in svgRect (gx + fromIntegral i * stepW) gy stepW gh (colorForVal v) ""
                        | i <- [0 .. nSteps - 1]
                        ]
                    <> svgText
                        (gx + gw + 5)
                        (gy + 10)
                        "start"
                        "#555"
                        labelFontSize
                        (T.pack (showFFloat (Just 2) vmax ""))
     in svgDoc
            (svgW lay)
            (svgH lay)
            (title <> cells <> colLabels <> rowLabels <> border <> gradLegend)

boxPlot ::
    [(Text, [Double])] ->
    Plot ->
    Text
boxPlot datasets cfg =
    let lay = mkLayout cfg
        stats = [(name, quartiles vals) | (name, vals) <- datasets]

        allVals = concatMap snd datasets
        ymin = if null allVals then 0 else minimum' allVals - abs (minimum' allVals) * 0.1
        ymax = if null allVals then 1 else maximum' allVals + abs (maximum' allVals) * 0.1

        nBoxes = length datasets
        cols = cycle (colorPalette cfg)

        groupW = plotW lay / fromIntegral (max 1 nBoxes)
        boxW = groupW * 0.6

        scY v = plotY lay + plotH lay - (v - ymin) / (ymax - ymin + eps) * plotH lay

        boxes =
            T.concat
                [ let bx = plotX lay + fromIntegral i * groupW + (groupW - boxW) / 2
                      midX = bx + boxW / 2
                      (minV, q1, med, q3, maxV) = qs
                      col = colorHex c

                      whiskerBot = svgLine midX (scY minV) midX (scY q1) col 1.5
                      capBot = svgLine (bx + boxW * 0.25) (scY minV) (bx + boxW * 0.75) (scY minV) col 1.5

                      boxY = scY q3
                      boxH = scY q1 - scY q3
                      box =
                        svgRect
                            bx
                            boxY
                            boxW
                            boxH
                            col
                            ( attr "fill-opacity" "0.3"
                                <> attr "stroke" col
                                <> attr "stroke-width" "1.5"
                                <> attr "rx" "2"
                            )

                      medLine = svgLine bx (scY med) (bx + boxW) (scY med) col 2.5

                      whiskerTop = svgLine midX (scY q3) midX (scY maxV) col 1.5
                      capTop = svgLine (bx + boxW * 0.25) (scY maxV) (bx + boxW * 0.75) (scY maxV) col 1.5
                   in whiskerBot <> capBot <> whiskerTop <> capTop <> box <> medLine
                | (i, (_, qs), c) <- zip3 [0 :: Int ..] stats cols
                ]

        catNames = map fst datasets
        axes = drawCatAxes cfg lay (ymin, ymax) catNames
        title = drawTitle cfg lay
        legend = drawLegend cfg lay [(name, col) | ((name, _), col) <- zip stats cols]
     in svgDoc (svgW lay) (svgH lay) (title <> axes <> boxes <> legend)


-- | Gaussian / normal-distribution chart in standard-deviation (z-score) units.
-- Mirrors 'Granite.gauss': a KDE bell curve with a stippled scatter fill, an
-- x-axis labelled in σ units, and lollipop annotations for named markers
-- (the largest z highlighted as the outlier).
gauss ::
    -- | Population sample (used to compute μ and σ)
    [Double] ->
    -- | Named markers as @(label, raw value)@; the largest z is highlighted
    [(Text, Double)] ->
    Plot ->
    Text
gauss population markers cfg =
    let n = length population
        mu = if n == 0 then 0 else sum population / fromIntegral n
        var =
            if n < 2
                then 0
                else sum [(x - mu) ^ (2 :: Int) | x <- population] / fromIntegral (n - 1)
        sigma = sqrt (max var eps)
        z v = (v - mu) / sigma

        zsData = map z population
        zsMark = [(name, z v) | (name, v) <- markers]
        maxMarkerZ = maximum' (0 : [zz | (_, zz) <- zsMark])

        allZ = zsData <> [zz | (_, zz) <- zsMark]
        zlo0 = minimum' (0 : allZ)
        zhi0 = maximum' (1 : allZ)
        padz = (zhi0 - zlo0) * 0.06 + 1e-9
        zmin = zlo0 - padz
        zmax = zhi0 + padz

        -- Gaussian KDE in z-space (Silverman bandwidth).
        sdz =
            let m = sum zsData / fromIntegral (max 1 n)
             in sqrt (max eps (sum [(zz - m) ^ (2 :: Int) | zz <- zsData] / fromIntegral (max 1 (n - 1))))
        hbw = max 1e-6 (1.06 * sdz * fromIntegral (max 1 n) ** (-0.2))
        dens x =
            sum [exp (negate ((x - zz) ^ (2 :: Int)) / (2 * hbw * hbw)) | zz <- zsData]
                / (fromIntegral (max 1 n) * hbw * sqrt (2 * pi))

        lay = mkLayout cfg
        baseY = plotY lay + plotH lay
        mx = mapX lay zmin zmax

        nGrid = max 8 (widthChars cfg * 3)
        zAt i = zmin + fromIntegral i / fromIntegral nGrid * (zmax - zmin)
        densVals = [dens (zAt i) | i <- [0 .. nGrid]]
        dmax = maximum' densVals + eps
        topFrac = 0.9
        densToY d = baseY - (d / dmax) * topFrac * plotH lay

        curvePts = [(mx (zAt i), densToY d) | (i, d) <- zip [0 :: Int ..] densVals]

        -- Light fill under the curve.
        fillPath =
            svgPath
                ( "M "
                    <> showD (fst (head curvePts))
                    <> " "
                    <> showD baseY
                    <> " "
                    <> T.concat ["L " <> showD x <> " " <> showD y <> " " | (x, y) <- curvePts]
                    <> "L "
                    <> showD (fst (last curvePts))
                    <> " "
                    <> showD baseY
                    <> " Z"
                )
                "#dfe4e8"
                (attr "fill-opacity" "0.6")
        curveStroke = svgPolyline curvePts "#5b6770" 2

        -- Faint dashed guide at the mean (z = 0).
        meanLine
            | zmin <= 0 && zmax >= 0 =
                "<line"
                    <> attr "x1" (showD (mx 0))
                    <> attr "y1" (showD (plotY lay))
                    <> attr "x2" (showD (mx 0))
                    <> attr "y2" (showD baseY)
                    <> attr "stroke" "#cfd6dc"
                    <> attr "stroke-width" "1"
                    <> attr "stroke-dasharray" "3 4"
                    <> "/>\n"
            | otherwise = ""

        -- Deterministic scatter fill, dot count per column ∝ curve height.
        nx = max 4 (widthChars cfg)
        cellPx = 14 :: Double
        hashI a = let b = a * 1103515245 + 12345 in b * 1103515245 + 12345
        frac k = fromIntegral (abs (hashI k) `mod` 1000) / 1000
        dots =
            T.concat
                [ let zc = zmin + (fromIntegral gx + 0.5) / fromIntegral nx * (zmax - zmin)
                      cxc = mx zc
                      yTop = densToY (dens zc)
                      colHpx = baseY - yTop
                      rowsHere = max 0 (floor (colHpx / cellPx)) :: Int
                   in T.concat
                        [ let kk = gx * 1000 + gy
                           in if abs (hashI (kk * 31 + 7)) `mod` 100 >= 78
                                then ""
                                else
                                    let jx = (frac (kk * 3 + 1) - 0.5) * (plotW lay / fromIntegral nx)
                                        jy = (frac (kk * 5 + 2) - 0.5) * cellPx
                                        dx = cxc + jx
                                        dy = yTop + (fromIntegral gy + 0.5) / fromIntegral (max 1 rowsHere) * colHpx + jy
                                     in svgCircle dx dy 1.3 "#aeb4bb"
                        | gy <- [0 .. rowsHere - 1]
                        ]
                | gx <- [0 .. nx - 1]
                ]

        -- σ x-axis: a tick for each integer standard deviation in range.
        xBaseline = svgLine (plotX lay) baseY (plotX lay + plotW lay) baseY "#aaa" 1
        sigInts = [k | k <- [ceiling zmin .. floor zmax :: Int], k /= 0]
        xticks =
            T.concat
                [ let xx = mx (fromIntegral k)
                   in svgLine xx baseY xx (baseY + 5) "#aaa" 1
                        <> svgText xx (baseY + 18) "middle" "#777" labelFontSize (T.pack (show k) <> "σ")
                | k <- sigInts
                ]
        avgLbl
            | zmin <= 0 && zmax >= 0 =
                svgText (mx 0) (baseY + 18) "middle" "#999" labelFontSize "average"
                    <> svgText (mx 0) (baseY + 32) "middle" "#bbb" (labelFontSize - 1) (T.pack (showFFloat (Just 2) mu ""))
            | otherwise = ""

        -- Lollipop annotations, stacked into lanes so labels never overlap.
        sigmaTxt zz = T.pack (showFFloat (Just 1) zz "") <> "σ"
        lblOf (name, zz) = name <> " " <> sigmaTxt zz
        wpx s = fromIntegral (T.length s) * 6.2
        sortedM = List.sortOn (\(_, zz) -> mx zz) zsMark
        updLane occ i v =
            let need = i + 1 - length occ
                occ' = if need > 0 then occ <> replicate need (-1 / 0) else occ
             in [if j == i then v else e | (j, e) <- zip [0 ..] occ']
        place _ [] = []
        place occ ((name, zz) : rest) =
            let s = lblOf (name, zz)
                cx = mx zz
                start = cx - wpx s / 2
                pick es i = case es of
                    [] -> i
                    (e : es') -> if start > e + 6 then i else pick es' (i + 1)
                row = pick occ 0
             in (row, name, zz, s) : place (updLane occ row (cx + wpx s / 2)) rest
        placed = place [] sortedM

        anchorFor cx
            | cx > plotX lay + plotW lay * 0.82 = "end"
            | cx < plotX lay + plotW lay * 0.18 = "start"
            | otherwise = "middle"

        markerEls =
            T.concat
                [ let cx = mx zz
                      isHi = zz >= maxMarkerZ - eps
                      col = if isHi then "#ff2e88" else "#3a86c8"
                      labelY = plotY lay + 12 + fromIntegral row * 15
                      fontSz = if isHi then labelFontSize + 2 else labelFontSize
                   in svgLine cx baseY cx (labelY + 4) col (if isHi then 1.8 else 1)
                        <> svgCircle cx baseY (if isHi then 6 else 3) col
                        <> svgText cx labelY (anchorFor cx) col fontSz s
                | (row, _name, zz, s) <- placed
                ]

        title = drawTitle cfg lay
     in svgDoc
            (svgW lay)
            (svgH lay)
            (title <> fillPath <> meanLine <> dots <> curveStroke <> xBaseline <> xticks <> avgLbl <> markerEls)
