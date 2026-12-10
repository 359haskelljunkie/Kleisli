module Kleisli.Rendering where

import Data.Array (Array, accumArray, (!))
import Data.Bits ((.|.))
import Data.Char (chr)
import Kleisli.Types
import Kleisli.Geometry (normAngle)

--------------------------------------------------------------------------------
-- Цветове (256-цветова палитра ANSI). Постоянните имена се ползват и от Terminal.
--------------------------------------------------------------------------------

skyBlue, electricCyan, seaGreen, coralRed,
  goldTint, dimGray, resetColor :: String

skyBlue      = "\ESC[38;5;51m"
electricCyan = "\ESC[38;5;51m"
seaGreen     = "\ESC[38;5;78m"
coralRed     = "\ESC[38;5;203m"
goldTint     = "\ESC[38;5;221m"
dimGray      = "\ESC[38;5;244m"
resetColor   = "\ESC[0m"

--------------------------------------------------------------------------------
-- Ден и нощ: палитрата потъмнява заедно със светлината
--------------------------------------------------------------------------------

data Phase = Day | Dusk | Night deriving (Eq, Show)

phaseOf :: Double -> Phase
phaseOf d
  | d >= 0.6  = Day
  | d >= 0.3  = Dusk
  | otherwise = Night

phaseName :: Phase -> String
phaseName Day   = "day"
phaseName Dusk  = "dusk"
phaseName Night = "night"

-- Слоеве: 0 риби и рамка, 1 растения, 2 тревога, 3 храна, 4 фон, 5 повърхност
-- и мехурчета, 6 светъл пясък, 7 тъмен пясък, 8 медуза, 9 раче, 10 камъни
paletteRow :: Phase -> [Int]
paletteRow Day   = [51, 78, 203, 221, 244, 51, 173, 130, 213, 208, 245]
paletteRow Dusk  = [45, 72, 167, 179, 242, 44, 137, 94, 176, 172, 242]
paletteRow Night = [33, 29, 131, 137, 239, 31, 94, 58, 133, 130, 238]

colorOf :: Phase -> Int -> String
colorOf ph k =
  let code = case drop k (paletteRow ph) of
               (n : _) -> n
               []      -> 51
  in "\ESC[38;5;" ++ show code ++ "m"

-- Праща цветен код само при смяна на цвета (много по-малко байтове на кадър)
colorRuns :: [(String, Char)] -> String
colorRuns = go ""
  where
    go _ [] = ""
    go cur ((c, ch) : rest)
      | c == cur  = ch : go cur rest
      | otherwise = c ++ (ch : go c rest)

--------------------------------------------------------------------------------
-- Силуети на рибите: растат с възрастта. Малките рибки са ">=>" - операторът
-- на Клайсли за композиция ("рибата"); обърнатата версия е "<=<".
--------------------------------------------------------------------------------

growthStage :: Fish -> Int
growthStage f
  | g < 0.35  = 0
  | g < 0.70  = 1
  | otherwise = 2
  where g = growthOf f

fishSprite :: Species -> Int -> Double -> String
fishSprite sp stage heading =
  let right = cos (normAngle heading) >= 0
  in case (sp, stage, right) of
       (Minnow, 0, True)     -> ">"
       (Minnow, 0, False)    -> "<"
       (Minnow, 1, True)     -> "=>"
       (Minnow, 1, False)    -> "<="
       (Minnow, _, True)     -> ">=>"
       (Minnow, _, False)    -> "<=<"
       (Goldfish, 0, True)   -> "o>"
       (Goldfish, 0, False)  -> "<o"
       (Goldfish, 1, True)   -> "(o>"
       (Goldfish, 1, False)  -> "<o)"
       (Goldfish, _, True)   -> "><(((o>"
       (Goldfish, _, False)  -> "<o)))><"
       (Predator, 0, True)   -> "(o>"
       (Predator, 0, False)  -> "<o)"
       (Predator, 1, True)   -> "><((o>"
       (Predator, 1, False)  -> "<o))><"
       (Predator, _, True)   -> "><((((((o>"
       (Predator, _, False)  -> "<o))))))><"

--------------------------------------------------------------------------------
-- Общи помощни неща
--------------------------------------------------------------------------------

type Cell = (Char, Int)

putAt :: Int -> Int -> String -> Int -> [((Int, Int), Cell)]
putAt r c s col =
  [ ((r, c + i), (ch, col)) | (i, ch) <- zip [0 ..] s
                            , r >= 0, r < rows, c + i >= 0, c + i < cols ]

-- Пясъкът на най-долния ред: оранжево-кафяви точки и запетайки
sandCell :: Int -> Cell
sandCell c =
  ( ".:,'" !! ((c * 7 + c `div` 3) `mod` 4)
  , if (c * 5 + c `div` 2) `mod` 3 == 0 then 7 else 6 )

fracPart :: Double -> Double
fracPart x = x - fromIntegral (floor x :: Int)

jellyBell :: Jelly -> String
jellyBell j = if jellyPhase j < 0.35 then "(O)" else "(o)"

jellyTentacles :: Jelly -> String
jellyTentacles j = if even (floor (jellyPhase j * 6) :: Int) then "/|\\" else "\\|/"

crabGlyph :: Crab -> String
crabGlyph c = if even (floor (crabStep c * 2) :: Int) then "/(oo)\\" else "-(oo)-"

markOf :: Mood -> String
markOf m = case m of
  Flee   -> "!"
  Hide   -> "#"
  Rest   -> "z"
  Hunt   -> "?"
  Feed   -> "."
  Social -> "+"
  Wander -> " "

--------------------------------------------------------------------------------
-- ASCII режим
--------------------------------------------------------------------------------

renderAscii :: World -> String
renderAscii w = unlines (top : body ++ [bottom] ++ map (++ "\ESC[K") status)
  where
    ph = phaseOf (daylight (wTime w))
    col = colorOf ph
    tick = floor (wTime w * 4) :: Int
    top = col 0 ++ "+" ++ replicate cols '-' ++ "+"
    bottom = col 0 ++ "+" ++ replicate cols '=' ++ "+"

    surface = [ ((0, c), (if even (c + tick) then '~' else '-', 5)) | c <- [0 .. cols - 1] ]
    sandDraw = [ ((rows - 1, c), sandCell c) | c <- [0 .. cols - 1] ]

    -- Камъни: два реда над пясъка
    rockDraw = concat
      [ putAt (rows - 3) (rc - 2) " .-. " 10 ++ putAt (rows - 2) (rc - 2) "(___)" 10
      | rc <- rockColumns ]

    -- Фонтанът е малка дюза на дъното
    fountainDraw = putAt (rows - 2) (round fountainX - 1) "(^)" 4

    -- Растенията: тънко стъбло от една скоба на ред
    plantDraw = concatMap drawPlant (wPlants w)
    drawPlant p =
      let baseRow = rows - 2
          topRow = max 1 (round (tankH - plantHeight p))
          center = round (plantX p) :: Int
          swayAt r =
            round (0.7 * sin (wTime w * 0.8
                            + plantAge p * 0.3
                            + fromIntegral r * 0.22)) :: Int
      in [ ((r, center + swayAt r), (if even r then '(' else ')', 1))
         | r <- [topRow .. baseRow]
         , center + swayAt r >= 0, center + swayAt r < cols ]

    bubbleDraw = concat [ putAt (round y) (round x) "o" 5 | V x y <- wBubbles w ]
    foodDraw = concat [ putAt (round y) (round x) "*" 3 | Food (V x y) _ <- wFood w ]

    crabDraw = concat
      [ putAt (rows - 2) (round (crabX c) - 3) (crabGlyph c) 9 | c <- wCrabs w ]

    jellyDraw = concat
      [ putAt jy (jx - 1) (jellyBell j) 8 ++ putAt (jy + 1) (jx - 1) (jellyTentacles j) 8
      | j <- wJellies w, let jx = round (jellyX j), let jy = round (jellyY j) ]

    -- Сегментите на тялото се рисуват като дискретни точки зад главата
    spineDraw = concat
      [ concat [ putAt (round sy) (round sx) "." 4 | V sx sy <- take n (drop 1 (bSpine (fBody f))) ]
      | f <- wFish w
      , let n = case growthStage f of { 0 -> 0; 1 -> 1; _ -> 99 } ]

    fishDraw = concat
      [ let b = fBody f
            V x y = bPos b
            glyph = fishSprite (fSpecies f) (growthStage f) (bHeading b)
        in putAt (round y) (round x - length glyph `div` 2) glyph 0
      | f <- wFish w ]

    moodDraw = concat
      [ let V x y = bPos (fBody f)
        in putAt (round y - 1) (round x) (markOf (fMood f)) (if fMood f == Flee then 2 else 4)
      | f <- wFish w, fMood f /= Wander ]

    canvas :: Array (Int, Int) Cell
    canvas = accumArray (\_ new -> new) (' ', 0) ((0, 0), (rows - 1, cols - 1))
               (surface ++ sandDraw ++ rockDraw ++ fountainDraw ++ plantDraw
                ++ bubbleDraw ++ foodDraw ++ crabDraw ++ spineDraw ++ jellyDraw
                ++ fishDraw ++ moodDraw)

    body =
      [ col 0 ++ "|"
          ++ colorRuns [ (col k, ch) | c <- [0 .. cols - 1], let (ch, k) = canvas ! (r, c) ]
          ++ col 0 ++ "|"
      | r <- [0 .. rows - 1] ]

    status = renderStatus w "ASCII"

--------------------------------------------------------------------------------
-- Брайлов режим: 2 колони x 4 реда субпиксели на клетка (160 x 96 точки)
--------------------------------------------------------------------------------

brailleBit :: Int -> Int -> Int
brailleBit dx dy = case (dx, dy) of
  (0, 0) -> 0x01
  (0, 1) -> 0x02
  (0, 2) -> 0x04
  (1, 0) -> 0x08
  (1, 1) -> 0x10
  (1, 2) -> 0x20
  (0, 3) -> 0x40
  (1, 3) -> 0x80
  _      -> 0

-- Точките са квадратни: 2 на колона и 4 на ред
discDots :: (Double, Double) -> Double -> [(Int, Int)]
discDots (cx, cy) r =
  [ (x, y) | x <- [floor (cx - r) .. ceiling (cx + r)]
           , y <- [floor (cy - r) .. ceiling (cy + r)]
           , let ddx = fromIntegral x - cx
           , let ddy = fromIntegral y - cy
           , ddx * ddx + ddy * ddy <= r * r ]

renderBraille :: World -> String
renderBraille w = unlines (top : body ++ [bottom] ++ map (++ "\ESC[K") status)
  where
    ph = phaseOf (daylight (wTime w))
    col = colorOf ph
    tick = floor (wTime w * 4) :: Int
    subW = cols * 2
    subH = rows * 4
    top = col 0 ++ "+" ++ replicate cols '-' ++ "+"
    bottom = col 0 ++ "+" ++ replicate cols '=' ++ "+"

    -- Клетъчни координати (x, ред) в субпиксели
    toSubD (V x y) = (x / tankW * fromIntegral (subW - 1), y / tankH * fromIntegral (subH - 1))
    toSub v = let (a, b) = toSubD v in (round a :: Int, round b :: Int)

    -- Всеки слой: (цвят, точки). Редът е от долу нагоре (по-късните прикриват цвета).
    sandDots =
      [ (6, [ (x, subH - 1) | x <- [0 .. subW - 1] ]
            ++ [ (x, subH - 2) | x <- [0 .. subW - 1], (x * 7) `mod` 5 < 3 ]
            ++ [ (x, subH - 3) | x <- [0 .. subW - 1], (x * 3) `mod` 7 == 0 ]) ]

    rockLayer =
      [ (10, [ (x, y) | (x, y) <- discDots (2 * fromIntegral rc, fromIntegral subH - 5.5) 6
                      , fromIntegral y <= fromIntegral subH - 5.5 + (0 :: Double) ])
      | rc <- rockColumns ]

    fountainLayer =
      [ (4, [ (x, y) | (x, y) <- discDots (2 * fountainX, fromIntegral subH - 5.5) 3
                     , fromIntegral y <= fromIntegral subH - 5.5 + (0 :: Double) ]) ]

    plantLayer =
      [ (1, [ (x, sy)
            | sy <- [plantTopDot .. subH - 5]
            , let sway = round (sin (wTime w * 0.8 + plantAge p * 0.3 + fromIntegral sy * 0.08) * 1.5) :: Int
                  x = sx + sway
            , x >= 0, x < subW ])
      | p <- wPlants w
      , let sx = round (plantX p / tankW * fromIntegral (subW - 1)) :: Int
      , let heightDots = max 1 (round (plantHeight p / tankH * fromIntegral subH)) :: Int
      , let plantTopDot = max 0 (subH - 4 - heightDots) ]

    bubbleLayer = [ (5, [ toSub v | v <- wBubbles w ]) ]

    foodLayer =
      [ (3, [ (sx + dx, sy + dy) | Food v _ <- wFood w
                                 , let (sx, sy) = toSub v
                                 , dx <- [0 .. 1], dy <- [0 .. 1] ]) ]

    crabLayer =
      [ (9, body' ++ claws ++ legs)
      | c <- wCrabs w
      , let (cx, _) = toSubD (V (crabX c) 0)
      , let cy = fromIntegral subH - 8.5 :: Double
      , let body' = [ (x, y) | (x, y) <- discDots (cx, cy) 3.2 ]
      , let ix = round cx :: Int
      , let iy = round cy :: Int
      , let claws = [ (ix + s * 5, iy - 3) | s <- [-1, 1] ]
                    ++ [ (ix + s * 6, iy - 4) | s <- [-1, 1] ]
                    ++ [ (ix + s * 5, iy - 4) | s <- [-1, 1] ]
      , let shift = if even (floor (crabStep c * 2) :: Int) then 0 else 1
      , let legs = [ (ix + i + shift, iy + j) | i <- [-4, -2, 2, 4], j <- [3, 4] ] ]

    jellyLayer =
      [ (8, bell ++ tentacles)
      | j <- wJellies w
      , let (jx, jy) = toSubD (V (jellyX j) (jellyY j))
      , let radius = if jellyPhase j < 0.35 then 4.0 else 5.5
      , let bell = [ (x, y) | (x, y) <- discDots (jx, jy) radius, fromIntegral y <= jy ]
      , let tentacles = [ (round (jx + k + 0.8 * sin (jellyPhase j * 2 * pi + fromIntegral i * 0.7 + k)), round jy + i)
                        | k <- [-3, -1.5, 0, 1.5, 3 :: Double], i <- [1 .. 7 :: Int] ] ]

    fishLayer =
      [ (0, [ (px + dx, py + dy)
            | pt <- bPos b : bSpine b
            , let (px, py) = toSub pt
            , (dx, dy) <- offsets ])
      | f <- wFish w
      , let b = fBody f
      , let offsets = case growthStage f of
                        0 -> [(0, 0)]
                        1 -> [ (x, y) | x <- [0, 1], y <- [0, 1] ]
                        _ -> [ (x, y) | x <- [-1 .. 1], y <- [-1 .. 1] ] ]

    layers = sandDots ++ rockLayer ++ fountainLayer ++ plantLayer ++ bubbleLayer
             ++ foodLayer ++ crabLayer ++ jellyLayer ++ fishLayer

    inGrid (x, y) = x >= 0 && x < subW && y >= 0 && y < subH

    maskGrid :: Array (Int, Int) Int
    maskGrid = accumArray (.|.) 0 ((0, 0), (rows - 1, cols - 1))
      [ ((y `div` 4, x `div` 2), brailleBit (x `mod` 2) (y `mod` 4))
      | (_, ds) <- layers, (x, y) <- ds, inGrid (x, y) ]

    colorGrid :: Array (Int, Int) Int
    colorGrid = accumArray (\_ new -> new) 0 ((0, 0), (rows - 1, cols - 1))
      [ ((y `div` 4, x `div` 2), if k == 6 && (x `div` 2) `mod` 3 == 0 then 7 else k)
      | (k, ds) <- layers, (x, y) <- ds, inGrid (x, y) ]

    cellOf r c =
      let m = maskGrid ! (r, c)
      in if m /= 0
           then (chr (0x2800 + m), colorGrid ! (r, c))
           else if r == 0
                  then (if even (c + tick) then '~' else '-', 5)
                  else (' ', 0)

    body =
      [ col 0 ++ "|"
          ++ colorRuns [ (col k, ch) | c <- [0 .. cols - 1], let (ch, k) = cellOf r c ]
          ++ col 0 ++ "|"
      | r <- [0 .. rows - 1] ]

    status = renderStatus w "BRAILLE 2x4"

--------------------------------------------------------------------------------
-- Статус
--------------------------------------------------------------------------------

renderStatus :: World -> String -> [String]
renderStatus w modeLabel =
  let ph = phaseOf (daylight (wTime w))
      c0 = colorOf ph 0
      c4 = colorOf ph 4
      count sp = length [ f | f <- wFish w, fSpecies f == sp ]
      young = length [ f | f <- wFish w, growthOf f < 1 ]
      avgOf sp sel =
        let xs = [ sel (fTraits f) | f <- wFish w, fSpecies f == sp ]
        in if null xs then 0 else sum xs / fromIntegral (length xs)
      fmt1 x = show (fromIntegral (round (x * 10) :: Int) / 10.0 :: Double)
  in
    [ c0 ++ " Kleisli [" ++ modeLabel ++ "]  |  t " ++ show (floor (wTime w) :: Int) ++ "s"
      ++ "  | " ++ phaseName ph
      ++ "  | minnows " ++ show (count Minnow)
      ++ "  | goldfish " ++ show (count Goldfish)
      ++ "  | predators " ++ show (count Predator)
      ++ "  | young " ++ show young
    , c4 ++ " gen " ++ show (wMaxGen w)
      ++ "  | births " ++ show (wBirths w)
      ++ "  | deaths " ++ show (wDeaths w)
      ++ "  | plants " ++ show (length (wPlants w))
      ++ "  | jellies " ++ show (length (wJellies w))
      ++ "  | crabs " ++ show (length (wCrabs w))
    , c4 ++ " minnow spd " ++ fmt1 (avgOf Minnow maxSpeed)
      ++ " sight " ++ fmt1 (avgOf Minnow sight)
      ++ "  | gold spd " ++ fmt1 (avgOf Goldfish maxSpeed)
      ++ " sight " ++ fmt1 (avgOf Goldfish sight)
      ++ "  | Ctrl-C" ++ resetColor ]
