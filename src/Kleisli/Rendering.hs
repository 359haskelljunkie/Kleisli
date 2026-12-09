module Kleisli.Rendering where

import Data.Array (Array, accumArray, (!))
import Data.Bits ((.|.))
import Data.Char (chr)
import Kleisli.Types
import Kleisli.Geometry (normAngle, len)

-- ANSI 256-color palette.
skyBlue, electricCyan, seaGreen, coralRed,
  goldTint, dimGray, resetColor :: String

skyBlue      = "\ESC[38;5;39m"
electricCyan = "\ESC[38;5;51m"
seaGreen     = "\ESC[38;5;78m"
coralRed     = "\ESC[38;5;203m"
goldTint     = "\ESC[38;5;221m"
dimGray      = "\ESC[38;5;244m"
resetColor   = "\ESC[0m"

tailWag :: Double -> Double -> String
tailWag speed phase
  | speed < 0.8 = "-"
  | otherwise   = case (floor phase :: Int) `mod` 4 of
      0 -> "~"
      1 -> "^"
      2 -> "~"
      _ -> "v"

-- Разпознаваеми ASCII силуети; огледално обръщане според посоката.
-- Запазваме хоризонталната форма и при движение нагоре/надолу, вместо
-- рибката да се превръща в единичен символ (^ или v).
fishSprite :: Species -> Double -> Double -> Double -> String
fishSprite sp heading _speed _phase =
  let facingRight = cos (normAngle heading) >= 0
  in case (sp, facingRight) of
       (Minnow, True)    -> "><>"
       (Minnow, False)   -> "<><"
       (Goldfish, True)  -> "><(((o>"
       (Goldfish, False) -> "<o)))><"
       (Predator, True)  -> "><((((((o>"
       (Predator, False) -> "<o))))))><"

--------------------------------------------------------------------------------
-- 6. Рендериране: ASCII режим и Брайлов режим (2x4 точки на клетка)
--------------------------------------------------------------------------------

putAt :: Int -> Int -> String -> [((Int, Int), Char)]
putAt r c s = [ ((r, c + i), ch) | (i, ch) <- zip [0..] s
              , r >= 0, r < rows, c + i >= 0, c + i < cols ]

colorize :: Int -> Int -> Char -> String
colorize r c ch
  | r == 0 = electricCyan ++ [ch]
  | ch `elem` "()" = seaGreen ++ [ch]
  | ch `elem` "|/\\" = seaGreen ++ [ch]
  | ch == '~' = electricCyan ++ [ch]
  | ch == 'o' = electricCyan ++ [ch]
  | ch == '*' = goldTint ++ [ch]
  | ch == '!' = coralRed ++ [ch]
  | ch `elem` "?z.+#^v" = dimGray ++ [ch]
  | otherwise = skyBlue ++ [ch]


renderAscii :: World -> String
renderAscii w = unlines (top : body ++ [bottom] ++ map (++ "\ESC[K") status)
  where
    tick = floor (wTime w * 4) :: Int
    top = skyBlue ++ "+" ++ replicate cols '-' ++ "+"
    bottom = skyBlue ++ "+" ++ replicate cols '=' ++ "+"
    surface = [((0, c), if even (c + tick) then '~' else '-') | c <- [0..cols - 1]]
    plants = concatMap drawPlant (wPlants w)

    drawPlant p =
      let baseRow = rows - 2
          topRow = max 1 (round (tankH - min 5.2 (plantHeight p)))
          center = round (plantX p)
          swayAt r =
            round (sin (wTime w * 0.8
                      + plantAge p * 0.3
                      + fromIntegral r * 0.22))
      in concat
           [ let x = center + swayAt r
                 leftGlyph = if even r then ')' else '('
                 rightGlyph = if even r then '(' else ')'
             in [ ((r, x - 1), leftGlyph)
                , ((r, x + 1), rightGlyph)
                ]
           | r <- [topRow .. baseRow]
           ]
    foodDraw = concat [putAt (round y) (round x) "*" | Food (V x y) _ <- wFood w]
    bubbleDraw = concat [putAt (round y) (round x) "o" | V x y <- wBubbles w]

    -- Сегментите на тялото се рисуват като дискретни точки зад главата
    spineDraw = concat
      [ concat [putAt (round sy) (round sx) "." | V sx sy <- drop 1 (bSpine (fBody f))]
      | f <- wFish w ]

    fishDraw = concat
      [ let b = fBody f
            V x y = bPos b
            spd = len (bVel b)
            glyph = fishSprite (fSpecies f) (bHeading b) spd (bPhase b)
        in putAt (round y) (round x - length glyph `div` 2) glyph
      | f <- wFish w ]

    moodDraw = concat
      [ let V x y = bPos (fBody f)
            mark = case fMood f of
              Flee   -> "!"
              Hide   -> "#"
              Rest   -> "z"
              Hunt   -> "?"
              Feed   -> "."
              Social -> "+"
              Wander -> " "
        in putAt (round y - 1) (round x) mark
      | f <- wFish w, fMood f /= Wander ]

    canvas :: Array (Int, Int) Char
    canvas = accumArray (\_ new -> new) ' ' ((0, 0), (rows - 1, cols - 1))
             (surface ++ plants ++ spineDraw ++ foodDraw ++ bubbleDraw ++ fishDraw ++ moodDraw)

    body =
      [ skyBlue ++ "|" ++ concat [colorize r c (canvas ! (r, c)) | c <- [0..cols - 1]] ++ skyBlue ++ "|"
      | r <- [0..rows - 1] ]

    status = renderStatus w "ASCII"

-- Брайлов режим: 2 колони x 4 реда субпиксели на клетка (160 x 96 точки)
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

renderBraille :: World -> String
renderBraille w = unlines (top : body ++ [bottom] ++ map (++ "\ESC[K") status)
  where
    subW = cols * 2
    subH = rows * 4
    top = skyBlue ++ "+" ++ replicate cols '-' ++ "+"
    bottom = skyBlue ++ "+" ++ replicate cols '=' ++ "+"

    -- Преобразуваме координатите на аквариума [0..tankW, 0..tankH] в субпиксели
    toSub (V x y) =
      let sx = round ((x / tankW) * fromIntegral (subW - 1))
          sy = round ((y / tankH) * fromIntegral (subH - 1))
      in (sx, sy)

    fishDots = concat
      [ let b = fBody f
            pts = bPos b : bSpine b
        in concat
           [ [ (px + dx, py + dy)
             | let (px, py) = toSub pt
             , dx <- [-1..1], dy <- [-1..1]
             , px + dx >= 0, px + dx < subW, py + dy >= 0, py + dy < subH ]
           | pt <- pts ]
      | f <- wFish w ]

    foodDots =
      [ (sx + dx, sy + dy)
      | Food v _ <- wFood w
      , let (sx, sy) = toSub v
      , dx <- [0..1], dy <- [0..1]
      , sx + dx >= 0, sx + dx < subW, sy + dy >= 0, sy + dy < subH ]

    bubbleDots = [toSub v | v <- wBubbles w]
    plantDots = concatMap plantPixels (wPlants w)

    plantPixels p =
      let sx = round ((plantX p / tankW) * fromIntegral (subW - 1))
          heightDots =
            max 1
              (round (min 5.2 (plantHeight p) / tankH
                       * fromIntegral subH))
          top = max 0 (subH - heightDots)
      in [ (x, sy)
         | sy <- [top .. subH - 1]
         , let sway = round
                 (sin (wTime w * 0.8
                     + plantAge p * 0.3
                     + fromIntegral sy * 0.08) * 1.5)
               x = sx + sway
         , x >= 0
         , x < subW
         ]

    dotGrid :: Array (Int, Int) Int
    dotGrid = accumArray (.|.) 0 ((0, 0), (subW - 1, subH - 1))
              [ ((px, py), 1)
              | (px, py) <- fishDots ++ foodDots ++ bubbleDots ++ plantDots ]

    cellChar r c =
      let mask = foldr (.|.) 0
            [ brailleBit dx dy
            | dy <- [0..3], dx <- [0..1]
            , dotGrid ! (c * 2 + dx, r * 4 + dy) /= 0 ]
      in if mask == 0 then ' ' else chr (0x2800 + mask)

    body =
      [ skyBlue ++ "|" ++ concat [skyBlue ++ [cellChar r c] | c <- [0..cols - 1]] ++ skyBlue ++ "|"
      | r <- [0..rows - 1] ]

    status = renderStatus w "BRAILLE 2x4"

renderStatus :: World -> String -> [String]
renderStatus w modeLabel =
  let count sp = length [f | f <- wFish w, fSpecies f == sp]
      preyFish = [f | f <- wFish w, fSpecies f /= Predator]
      avgSpeed = if null preyFish
                 then 0
                 else sum (map (maxSpeed . fTraits) preyFish) / fromIntegral (length preyFish)
      avgSight = if null preyFish
                 then 0
                 else sum (map (sight . fTraits) preyFish) / fromIntegral (length preyFish)
      fmt1 x = show (fromIntegral (round (x * 10) :: Int) / 10.0 :: Double)
  in
    [ skyBlue ++ " Kleisli [" ++ modeLabel ++ "]  |  t " ++ show (floor (wTime w) :: Int) ++ "s"
      ++ "  | minnows " ++ show (count Minnow)
      ++ "  | goldfish " ++ show (count Goldfish)
      ++ "  | predators " ++ show (count Predator)
      ++ "  | plants " ++ show (length (wPlants w))
    , dimGray ++ " gen " ++ show (wMaxGen w)
      ++ "  | births " ++ show (wBirths w)
      ++ "  | deaths " ++ show (wDeaths w)
      ++ "  | spd " ++ fmt1 avgSpeed
      ++ "  | sight " ++ fmt1 avgSight
      ++ "  | Ctrl-C" ++ resetColor ]

--------------------------------------------------------------------------------
-- Главен цикъл
--------------------------------------------------------------------------------
