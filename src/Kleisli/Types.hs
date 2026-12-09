{-# LANGUAGE DeriveFunctor #-}
module Kleisli.Types where

import Control.Monad (ap, liftM)
import Data.Bits (shiftR, xor)
import Data.Word (Word64)

-- Random generator and its pure state monad.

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

-- Basic vector type.
data V = V !Double !Double deriving (Eq, Show)

-- SplitMix64 generator state.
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

-- Aquarium dimensions and simulation settings.
data RenderMode = AsciiMode | BrailleMode deriving (Eq, Show)

cols, rows :: Int
cols = 80
rows = 24

tankW, tankH :: Double
tankW = fromIntegral cols
tankH = fromIntegral rows

frameMicros :: Int
frameMicros = 33000

maxPop :: Int
maxPop = 12

kelpColumns :: [Int]
kelpColumns = [6, 15, 27, 41, 55, 69]

--------------------------------------------------------------------------------
-- Видове, настроения и еволюиращ геном (Traits)
--------------------------------------------------------------------------------

-- Species, moods and inherited traits.
data Species = Minnow | Goldfish | Predator deriving (Eq, Show)
data Mood = Wander | Feed | Hunt | Flee | Hide | Rest | Social deriving (Eq, Show)

data Traits = Traits
  { maxSpeed   :: !Double
  , turnRate   :: !Double   -- радиани в секунда
  , hungerRate :: !Double
  , sight      :: !Double
  , fearRadius :: !Double
  , reach      :: !Double
  , boldness   :: !Double
  } deriving (Eq, Show)

-- Body control and physical state.
data Control = Control
  { cTurn   :: !Double   -- желано завиване в [-1, 1]
  , cThrust :: !Double   -- тяга в [0, 1.4]
  }

data Body = Body
  { bPos     :: !V
  , bVel     :: !V
  , bHeading :: !Double   -- посока на носа в радиани
  , bPhase   :: !Double   -- фаза на опашката
  , bSpine   :: ![V]      -- верига сегменти зад главата (от най-близкия до опашката)
  }

-- Planning and brain state types.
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
  , pFlockCo   :: !(Maybe V)   -- център на ятото
  , pFlockSep  :: !V           -- вектор за отдалечаване от прекалено близки риби
  , pFlockHead :: !(Maybe Double) -- среден курс на съседите
  , pInKelp    :: !Bool
  , pAte       :: !Bool
  }

data Decision = Decision
  { dTurn   :: !Double
  , dThrust :: !Double
  , dMood   :: !Mood
  , dHunger :: !Double
  , dEnergy :: !Double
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
  }


-- Organisms and ecosystem state.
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
  }


