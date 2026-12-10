{-# LANGUAGE DeriveFunctor #-}
module Kleisli.Types where

import Control.Monad (ap, liftM)
import Data.Bits (shiftR, xor)
import Data.Word (Word64)

--------------------------------------------------------------------------------
-- Чиста монада за случайност в Клайсли стрелките (RandM)
--------------------------------------------------------------------------------

newtype RandM a = RandM { runRandM :: Gen -> (a, Gen) }

instance Functor RandM where
  fmap = liftM

instance Applicative RandM where
  pure x = RandM $ \g -> (x, g)
  (<*>)  = ap

instance Monad RandM where
  RandM f >>= k = RandM $ \g ->
    let (a, g') = f g
    in runRandM (k a) g'

randM :: RandM Double
randM = RandM rand

randRange :: Double -> Double -> RandM Double
randRange lo hi = do
  r <- randM
  pure (lo + r * (hi - lo))

--------------------------------------------------------------------------------
-- Вектор и генератор на случайни числа
--------------------------------------------------------------------------------

data V = V !Double !Double deriving (Eq, Show)

-- SplitMix64
newtype Gen = Gen Word64

rand :: Gen -> (Double, Gen)
rand (Gen s) =
  let s' = s + 0x9E3779B97F4A7C15
      z1 = (s' `xor` (s' `shiftR` 30)) * 0xBF58476D1CE4E5B9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
      z3 = z2 `xor` (z2 `shiftR` 31)
  in (fromIntegral (z3 `shiftR` 11) / 9007199254740992, Gen s')

--------------------------------------------------------------------------------
-- Параметри на аквариума и режими на визуализация
--------------------------------------------------------------------------------

data RenderMode = AsciiMode | BrailleMode deriving (Eq, Show)

cols, rows :: Int
cols = 80
rows = 24

tankW, tankH :: Double
tankW = fromIntegral cols
tankH = fromIntegral rows

-- Най-ниският ред, до който плуват рибите. Растенията стигат до ред
-- tankH - 2, затова рибите могат да се скрият в тях.
swimFloor :: Double
swimFloor = tankH - 2

frameMicros :: Int
frameMicros = 33000

maxPop, maxPredators, maxPlants :: Int
maxPop = 34
maxPredators = 3
maxPlants = 14

kelpColumns :: [Int]
kelpColumns = [6, 15, 27, 41, 55, 69]

-- Украса на дъното: камъни (центрове по колони) и фонтан от мехурчета
rockColumns :: [Int]
rockColumns = [10, 33, 48, 62, 75]

fountainX :: Double
fountainX = 20

-- Денонощие: пълният цикъл е dayLength секунди. Светлината е в [0, 1]:
-- 1 е пладне, 0 е среднощ. Симулацията започва сутрин.
dayLength :: Double
dayLength = 120

daylight :: Double -> Double
daylight t = 0.5 + 0.5 * sin (2 * pi * t / dayLength)

isNight :: Double -> Bool
isNight d = d < 0.3

-- Хищникът ловува при по-малък глад нощем
predatorHungerThreshold :: Double -> Double
predatorHungerThreshold d = if isNight d then 0.30 else 0.45

--------------------------------------------------------------------------------
-- Видове, настроения и еволюиращ геном (Traits)
--------------------------------------------------------------------------------

data Species = Minnow | Goldfish | Predator deriving (Eq, Show)
data Mood = Wander | Feed | Hunt | Flee | Hide | Rest | Social deriving (Eq, Show)

data Traits = Traits
  { maxSpeed   :: !Double   -- клетки/сек при пълна тяга
  , turnRate   :: !Double   -- максимална ъглова скорост, радиани в секунда
  , hungerRate :: !Double
  , sight      :: !Double
  , fearRadius :: !Double
  , reach      :: !Double
  , boldness   :: !Double
  } deriving (Eq, Show)

--------------------------------------------------------------------------------
-- Тяло: команда и физично състояние
--------------------------------------------------------------------------------

data Control = Control
  { cTurn    :: !Double   -- желан завой в [-1, 1], дял от turnRate
  , cThrust  :: !Double   -- тяга в [0, 1.45], дял от maxSpeed
  , cStartle :: !Bool     -- C-start: рязък завой и тласък (само за един такт)
  }

data Body = Body
  { bPos     :: !V
  , bVel     :: !V
  , bHeading :: !Double   -- посока на носа в радиани
  , bPhase   :: !Double   -- фаза на опашката
  , bSpine   :: ![V]      -- верига сегменти зад главата (от най-близкия до опашката)
  }

--------------------------------------------------------------------------------
-- Планиране и състояние на мозъка
--------------------------------------------------------------------------------

data Cofree f a = a :< f (Cofree f a) deriving Functor

data ActionStep = ActionStep
  { asMood   :: !Mood
  , asTurn   :: !Double
  , asThrust :: !Double
  , asScore  :: !Double
  }

type PlanTree = Cofree [] ActionStep
newtype BrainM m = BrainM { runBrainM :: Percept -> m (Decision, BrainM m) }

data Percept = Percept
  { pPos       :: !V
  , pVel       :: !V
  , pHeading   :: !Double
  , pDt        :: !Double
  , pFood      :: !(Maybe V)
  , pPrey      :: !(Maybe V)
  , pThreat    :: !(Maybe V)
  , pShelter   :: !(Maybe V)
  , pFlockCo   :: !(Maybe V)      -- център на ятото
  , pFlockSep  :: !V              -- вектор за отдалечаване от прекалено близки риби
  , pFlockHead :: !(Maybe Double) -- среден курс на съседите
  , pInKelp    :: !Bool
  , pAte       :: !Bool
  , pDaylight  :: !Double         -- светлина в [0, 1]
  }

data Decision = Decision
  { dTurn    :: !Double
  , dThrust  :: !Double
  , dMood    :: !Mood
  , dHunger  :: !Double
  , dEnergy  :: !Double
  , dStartle :: !Bool
  }

data Mem = Mem
  { mHunger     :: !Double
  , mEnergy     :: !Double
  , mMood       :: !Mood
  , mGoal       :: !V
  , mTimer      :: !Double
  , mBurstTimer :: !Double   -- таймер за burst-and-glide импулс
  , mCurious    :: !Double
  , mSocial     :: !Double
  , mCool       :: !Double   -- време до следващо възможно стряскане
  }

--------------------------------------------------------------------------------
-- Организми и състояние на света
--------------------------------------------------------------------------------

data Fish = Fish
  { fId      :: !Int
  , fSpecies :: !Species
  , fTraits  :: !Traits
  , fGenNum  :: !Int
  , fBrain   :: BrainM RandM
  , fBody    :: !Body
  , fMood    :: !Mood
  , fHunger  :: !Double
  , fEnergy  :: !Double
  , fAge     :: !Double
  , fLife    :: !Double
  , fBreed   :: !Double
  }

data Food = Food !V !Double

data Plant = Plant
  { plantX      :: !Double
  , plantHeight :: !Double
  , plantHealth :: !Double
  , plantAge    :: !Double
  } deriving (Eq, Show)

-- Растеж: от 0 (новородена) до 1 (напълно пораснала на петата част от живота)
growthOf :: Fish -> Double
growthOf f = min 1 (fAge f / max 1 (0.2 * fLife f))

-- Медуза: пулсира (фаза в цикли), носи се нагоре-надолу около дълбочина jellyBase
data Jelly = Jelly
  { jellyX     :: !Double
  , jellyY     :: !Double
  , jellyPhase :: !Double
  , jellyDrift :: !Double   -- хоризонтална скорост, клетки/сек
  , jellyBase  :: !Double   -- средна дълбочина (ред)
  } deriving (Eq, Show)

-- Раче: ходи по дъното и яде паднала храна
data Crab = Crab
  { crabX     :: !Double
  , crabDir   :: !Double    -- -1, 0 или 1
  , crabTimer :: !Double    -- време до промяна на посоката
  , crabStep  :: !Double    -- фаза на краката
  } deriving (Eq, Show)

data World = World
  { wFish      :: [Fish]
  , wFood      :: [Food]
  , wBubbles   :: [V]
  , wPlants    :: [Plant]
  , wGen       :: !Gen
  , wTime      :: !Double
  , wNextId    :: !Int
  , wBirths    :: !Int
  , wDeaths    :: !Int
  , wMaxGen    :: !Int
  , wJellies   :: [Jelly]
  , wCrabs     :: [Crab]
  }
