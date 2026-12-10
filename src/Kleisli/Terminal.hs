{-# LANGUAGE BangPatterns #-}
module Kleisli.Terminal (runApp) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO
import System.Environment (getArgs)
import Kleisli.Types
import Kleisli.Ecosystem
import Kleisli.Rendering

-- Short in-program guide, shown before the aquarium starts.
welcomeScreen :: String
welcomeScreen = unlines
  [ skyBlue ++ "  K L E I S L I  <@)))><" ++ resetColor
  , ""
  , "  Малка автономна екосистема, изследваща Haskell и изкуствения живот."
  , ""
  , "  КАКВО НАБЛЮДАВАТЕ"
  , "  >=>             дребна рибка (Minnow) - операторът на Клайсли"
  , "  ><(((o>         златна рибка (Goldfish)"
  , "  ><((((((o>      хищник (Predator)"
  , "  (O)  /|\\        медуза            /(oo)\\   раче"
  , "  *               храна      ) (  водни растения      . : , '  пясък"
  , ""
  , "  ПОВЕДЕНИЕ"
  , "  ! бягство       # укриване       ? лов"
  , "  . хранене       z почивка       + социално взаимодействие"
  , ""
  , "  Малките рибки растат: новородените са по-къси, а възрастните се размножават."
  , "  Има ден и нощ: нощем цветовете потъмняват, рибите спят, а хищникът ловува."
  , "  Рачето чисти храната от дъното, а фонтанът и камъните променят течението."
  , ""
  , "  ASCII е стандартният режим. Стартирайте с --braille за Брайл 2x4."
  , "  Натиснете Enter, за да започнете..."
  ]

loop :: RenderMode -> World -> Word64 -> IO ()
loop mode !w !t0 = do
  let frame = case mode of
        AsciiMode   -> renderAscii w
        BrailleMode -> renderBraille w
  putStr ("\ESC[H" ++ frame)
  hFlush stdout
  t1 <- getMonotonicTimeNSec
  let spent = fromIntegral (t1 - t0) / 1000 :: Double
  threadDelay (max 0 (frameMicros - round spent))
  t2 <- getMonotonicTimeNSec
  let dt = min 0.08 (fromIntegral (t2 - t0) / 1e9)
  loop mode (step dt w) t2

parseMode :: [String] -> RenderMode
parseMode args
  | any (`elem` ["--braille", "-b"]) args = BrailleMode
  | otherwise = AsciiMode

runApp :: IO ()
runApp = do
  args <- getArgs
  let mode = parseMode args
  hSetBuffering stdout (BlockBuffering Nothing)
  putStr ("\ESC[2J\ESC[H" ++ welcomeScreen)
  hFlush stdout
  _ <- getLine
  seed <- getMonotonicTimeNSec
  t0 <- getMonotonicTimeNSec
  putStr ("\ESC[2J\ESC[H\ESC[?25l" ++ skyBlue)
  loop mode (initWorld seed) t0 `finally`
    (putStr (resetColor ++ "\ESC[?25h\n") >> hFlush stdout)
