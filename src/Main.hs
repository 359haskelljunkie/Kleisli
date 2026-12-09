{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFunctor #-}
-- Kleisli <@)))>< — разширена версия с курс, завой, опашка, burst-and-glide,
-- ято (alignment + separation), сегментирано тяло и втори режим с Брайл (2x4).
-- Компилация: ghc -O2 Kleisli.hs -o kleisli
-- Стартиране: ./kleisli          (ASCII режим)
--             ./kleisli --braille (режим с Брайлови точки 2x4)
module Main where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (ap, liftM)
import Data.Array (Array, accumArray, (!))
import Data.Bits (shiftR, xor, (.|.))
import Data.Char (chr)
import Data.List (maximumBy, minimumBy)
import Data.Ord (comparing)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.IO

--------------------------------------------------------------------------------
-- Цветове (256-цветова ANSI палитра)
--------------------------------------------------------------------------------

skyBlue, electricCyan, seaGreen, coralRed,
  goldTint, dimGray, resetColor :: String

skyBlue      = "\ESC[38;5;39m"
electricCyan = "\ESC[38;5;51m"
seaGreen     = "\ESC[38;5;78m"
coralRed     = "\ESC[38;5;203m"
goldTint     = "\ESC[38;5;221m"
dimGray      = "\ESC[38;5;244m"
resetColor   = "\ESC[0m"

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
-- Вектори и ъглова геометрия
--------------------------------------------------------------------------------

data V = V !Double !Double deriving (Eq, Show)

infixl 6 ^+^, ^-^
infixl 7 *^

(^+^), (^-^) :: V -> V -> V
V a b ^+^ V c d = V (a + c) (b + d)
V a b ^-^ V c d = V (a - c) (b - d)

(*^) :: Double -> V -> V
k *^ V a b = V (k * a) (k * b)

len :: V -> Double
len (V x y) = sqrt (x * x + y * y)

unit :: V -> V
unit v = let n = len v in if n < 1e-9 then V 0 0 else (1 / n) *^ v

-- Клетките са ~2x по-високи от широки при рендериране
dist :: V -> V -> Double
dist (V x y) (V a b) = sqrt ((x - a) * (x - a) + 4 * (y - b) * (y - b))

-- Нормализира ъгъл в интервала [-pi, pi]
normAngle :: Double -> Double
normAngle a =
  let twoPi = 2 * pi
      x = (a + pi) `mod'` twoPi - pi
  in if x < -pi then x + twoPi else x
  where
    mod' x y = x - fromIntegral (floor (x / y) :: Int) * y

-- Желан ъгъл на завиване [-1, 1] към целева точка
turnToward :: Double -> Double -> V -> V -> Double
turnToward heading turnRate pos target =
  let d = target ^-^ pos
  in if len d < 1e-6
       then 0
       else
         let desired = atan2 (2 * sndY d) (fstX d)
             diff = normAngle (desired - heading)
             maxStep = max 0.05 turnRate
         in max (-1) (min 1 (diff / maxStep))
  where
    fstX (V x _) = x
    sndY (V _ y) = y

--------------------------------------------------------------------------------
-- SplitMix64 генератор на случайни числа
--------------------------------------------------------------------------------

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

frameMicros :: Int
frameMicros = 33000

maxPop :: Int
maxPop = 12

kelpColumns :: [Int]
kelpColumns = [6, 15, 27, 41, 55, 69]

--------------------------------------------------------------------------------
-- Видове, настроения и еволюиращ геном (Traits)
--------------------------------------------------------------------------------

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

baseTraits :: Species -> Traits
baseTraits Minnow   = Traits 9.5  5.2 0.042 21.0 14.0 2.0 0.45
baseTraits Goldfish = Traits 7.4  4.0 0.034 25.0 17.0 2.4 0.35
baseTraits Predator = Traits 7.2  3.3 0.024 32.0 0.0  3.8 0.80

metabolicCost :: Traits -> Double
metabolicCost t =
  0.020 + 0.0016 * maxSpeed t + 0.0004 * sight t + 0.0012 * turnRate t

mutate :: Double -> Double -> Double -> RandM Double
mutate lo hi val = do
  delta <- randRange (-0.12) 0.12
  pure (max lo (min hi (val * (1.0 + delta))))

inheritTraits :: Species -> Traits -> Traits -> RandM Traits
inheritTraits sp a b = do
  let mix x y = (x + y) * 0.5
  spd <- mutate 4.5 13.5 (mix (maxSpeed a) (maxSpeed b))
  trn <- mutate 2.0 7.5  (mix (turnRate a) (turnRate b))
  hng <- mutate 0.015 0.075 (mix (hungerRate a) (hungerRate b))
  sgt <- mutate 12.0 42.0 (mix (sight a) (sight b))
  fer <- if sp == Predator
         then pure 0
         else mutate 8.0 26.0 (mix (fearRadius a) (fearRadius b))
  bld <- mutate 0.05 0.95 (mix (boldness a) (boldness b))
  pure (Traits spd trn hng sgt fer (reach (baseTraits sp)) bld)

--------------------------------------------------------------------------------
-- 1. Разделяне на Тяло (Body), Управление (Control) и Мозък (BrainM)
--------------------------------------------------------------------------------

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

-- Чиста функция на тялото: тяга действа по посока на носа, завоят е ограничен от turnRate
stepBody :: Double -> Double -> V -> Control -> Body -> Body
stepBody dt maxTurnRate current (Control rawTurn rawThrust) b =
  let turnCmd = max (-1) (min 1 rawTurn)
      thrustCmd = max 0 (min 1.45 rawThrust)
      -- Индивидуалната генетична характеристика вече управлява реалния завой.
      -- Долната граница предпазва от нулева или невалидна скорост на завъртане.
      effectiveTurnRate = max 0.05 maxTurnRate
      heading' = normAngle
        (bHeading b + turnCmd * effectiveTurnRate * dt)
      noseDir = V (cos heading') (0.5 * sin heading')
      -- Съпротивление на водата + тласък напред по носа + леко течение
      drag = exp (-1.6 * dt)
      accel = (thrustCmd * 16.0) *^ noseDir ^+^ current
      vel0 = drag *^ bVel b ^+^ dt *^ accel
      -- Рибата се движи предимно напред по носа си (малко странично плъзгане при рязък завой)
      forwardSpeed = max 0 (fstV vel0 * cos heading' + 2.0 * sndV vel0 * sin heading')
      speed' = min 14.0 (max (if thrustCmd > 0.1 then 1.2 else 0.0) forwardSpeed)
      vel' = V (speed' * cos heading') (0.5 * speed' * sin heading')

      V nx ny = bPos b ^+^ dt *^ vel'
      clamp lo hi x v
        | x < lo    = (lo, abs v * 0.45)
        | x > hi    = (hi, negate (abs v) * 0.45)
        | otherwise = (x, v)
      (x, vx') = clamp 2 (tankW - 2) nx (fstV vel')
      (y, vy') = clamp 2 (tankH - 4) ny (sndV vel')
      pos' = V x y
      actualSpeed = sqrt (vx' * vx' + 4 * vy' * vy')

      -- Фазата на опашката расте със скоростта; при плъзгане бързо затихва
      phase' = bPhase b + actualSpeed * dt * (1.35 + 1.8 * thrustCmd)

      -- Сегментите следват главата с фиксирана стъпка за плавно извиване
      segSpacing = 0.72
      spine' = followChain pos' segSpacing (bSpine b)
  in Body pos' (V vx' vy') heading' phase' spine'
  where
    fstV (V a _) = a
    sndV (V _ c) = c

followChain :: V -> Double -> [V] -> [V]
followChain _ _ [] = []
followChain leader spacing (seg:rest) =
  let delta = seg ^-^ leader
      d = dist leader seg
      seg' = if d < 1e-6
               then leader ^-^ V spacing 0
               else leader ^+^ ((spacing / max spacing d) *^ delta)
  in seg' : followChain seg' spacing rest

--------------------------------------------------------------------------------
-- Коиндуктивно планиране (Cofree) + Клайсли мозък (BrainM)
--------------------------------------------------------------------------------

data Cofree f a = a :< f (Cofree f a) deriving Functor

data ActionStep = ActionStep
  { asMood   :: !Mood
  , asTurn   :: !Double
  , asThrust :: !Double
  , asScore  :: !Double
  }

type PlanTree = Cofree [] ActionStep

bestPlan :: PlanTree -> ActionStep
bestPlan (root :< []) = root
bestPlan (root :< branches) =
  let childBest = maximumBy (comparing asScore) (map bestPlan branches)
  in root { asScore = asScore root + 0.55 * asScore childBest }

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

-- Връща ъгъл на завиване [-1, 1] встрани от заплахата (включва рязък C-start при близост)
fleeTurn :: Double -> Double -> V -> V -> (Double, Double)
fleeTurn heading trRate pos threat =
  let d = dist pos threat
      awayVec = pos ^-^ threat
      awayAngle = atan2 (2 * sndV awayVec) (fstX awayVec)
      -- C-start: при много близка заплаха завихме рязко (~115 градуса) встрани
      cStart = d < 7.0
      targetAngle = if cStart
                      then normAngle (awayAngle + if normAngle (awayAngle - heading) >= 0 then 1.9 else -1.9)
                      else awayAngle
      diff = normAngle (targetAngle - heading)
      turnCmd = max (-1) (min 1 (diff / max 0.05 trRate))
      thrustCmd = if cStart then 1.42 else 1.22
  in (turnCmd, thrustCmd)
  where
    fstX (V x _) = x
    sndV (V _ y) = y

buildPlans :: Species -> Traits -> Mem -> Percept -> Double -> [PlanTree]
buildPlans sp t m p burstPulse =
  let pos = pPos p
      hdg = pHeading p
      tr  = turnRate t
      -- Избягване на стените като корекция на целевата посока
      wallMarginX = if fstX pos < 6 then 1 else if fstX pos > tankW - 6 then -1 else 0
      wallMarginY = if sndY pos < 4 then 1 else if sndY pos > tankH - 5 then -1 else 0
      hasWall = wallMarginX /= 0 || wallMarginY /= 0
      wallTarget = V (max 4 (min (tankW - 4) (fstX pos + 8 * fromIntegral wallMarginX)))
                     (max 3 (min (tankH - 4) (sndY pos + 6 * fromIntegral wallMarginY)))

      baseThrust = if burstPulse > 0 then 1.15 else 0.22

      fleePlan = case pThreat p of
        Nothing -> []
        Just th ->
          let d = dist pos th
              urgency = (fearRadius t - d + 5) * 3.2
              (ft, fth) = fleeTurn hdg tr pos th
              followUp = case pShelter p of
                Nothing -> []
                Just sh -> [ActionStep Hide (turnToward hdg tr pos sh) 1.05 (urgency * 0.8) :< []]
          in [ActionStep Flee ft fth urgency :< followUp]

      hidePlan = case (pThreat p, pShelter p) of
        (Just th, Just sh) ->
          let safety = (1.0 - boldness t) * 26.0 + if pInKelp p then 14.0 else 0.0
              (ht, hth) = if pInKelp p
                             then (0.0, 0.12) -- притаена в водораслите
                             else (turnToward hdg tr pos sh, 1.05)
              next = [ActionStep Flee (fst (fleeTurn hdg tr pos th)) 1.2 10.0 :< []]
          in [ActionStep Hide ht hth safety :< next]
        _ -> []

      huntPlan = case (sp == Predator, pPrey p) of
        (True, Just pr) | mHunger m > 0.25 ->
          let d = dist pos pr
              drive = mHunger m * 42.0 - d * 0.45
              ht = turnToward hdg tr pos pr
              hth = if d < 8 then 1.25 else max 0.55 burstPulse
              burst = [ActionStep Hunt ht 1.3 (drive * 0.7) :< []]
          in [ActionStep Hunt ht hth drive :< burst]
        _ -> []

      feedPlan = case (sp /= Predator, pFood p) of
        (True, Just fd) | mHunger m > 0.25 ->
          let d = dist pos fd
              drive = mHunger m * 36.0 - d * 0.4
              ft = turnToward hdg tr pos fd
              fth = if d < 6 then 0.85 else max 0.45 burstPulse
          in [ActionStep Feed ft fth drive :< []]
        _ -> []

      restPlan =
        let need = if (mMood m == Rest && mEnergy m < 0.72) || mEnergy m < 0.14
                   then (1.0 - mEnergy m) * 40.0
                   else 0.0
        in if need > 0 then [ActionStep Rest 0.0 0.0 need :< []] else []

      -- Ято: комбинация от отдалечаване (separation), подравняване (alignment) и привличане (cohesion)
      flockTurn =
        let sep = pFlockSep p
            sepTurn = if len sep > 0.2
                        then 0.75 * turnToward hdg tr pos (pos ^+^ (5.0 *^ sep))
                        else 0.0
            alignTurn = case pFlockHead p of
                          Nothing -> 0.0
                          Just avgH -> 0.45 * max (-1) (min 1 (normAngle (avgH - hdg) / max 0.05 tr))
            cohTurn = case pFlockCo p of
                        Nothing -> 0.0
                        Just co -> 0.35 * turnToward hdg tr pos co
        in max (-1) (min 1 (sepTurn + alignTurn + cohTurn))

      wanderMood = if mSocial m > 0 && maybe False (const True) (pFlockCo p) then Social else Wander
      goalTurn = if hasWall
                   then turnToward hdg tr pos wallTarget
                   else turnToward hdg tr pos (mGoal m)
      combinedTurn = max (-1) (min 1 (0.55 * goalTurn + 0.45 * flockTurn))
      wThrust = if wanderMood == Social then baseThrust * 0.85 else baseThrust
      basePlan = [ActionStep wanderMood combinedTurn wThrust 8.0 :< []]

  in fleePlan ++ hidePlan ++ huntPlan ++ feedPlan ++ restPlan ++ basePlan
  where
    fstX (V x _) = x
    sndY (V _ y) = y

brainM :: Species -> Traits -> Mem -> BrainM RandM
brainM sp t m = BrainM $ \p -> do
  let dt = pDt p
      speed = len (pVel p)
      resting = mMood m == Rest
      hasFlock = maybe False (const True) (pFlockCo p)

      hunger
        | pAte p    = max 0 (mHunger m - if sp == Predator then 0.58 else 0.50)
        | otherwise = min 1 (mHunger m + hungerRate t * dt)

      energy
        | resting   = min 1 (mEnergy m + 0.18 * dt)
        | otherwise = max 0 (mEnergy m - metabolicCost t * dt * (0.35 + speed / maxSpeed t))

  (goal, timer) <-
    if dist (pPos p) (mGoal m) < 3.5 || mTimer m <= 0
      then do
        gx <- randRange 4 (tankW - 4)
        gy <- randRange 3 (tankH - 4)
        tm <- randRange 3.0 9.0
        pure (V gx gy, tm)
      else pure (mGoal m, mTimer m - dt)

  -- 4. Burst-and-glide: периодичен импулс на тяга, последван от плъзгане
  rBurst <- randM
  (burstTimer', burstPulse) <-
    if mBurstTimer m > 0
      then pure (mBurstTimer m - dt, 1.0)
      else if not resting && rBurst < dt * (0.55 + 0.25 * mCurious m)
             then pure (0.45, 1.0)
             else pure (0.0, 0.0)

  rSocial <- randM
  let socialT
        | mMood m == Social                = mSocial m - dt
        | hasFlock && rSocial < dt * 0.45  = 3.5
        | otherwise                        = 0

      mem1 = m { mHunger = hunger, mEnergy = energy, mGoal = goal
               , mTimer = timer, mBurstTimer = burstTimer', mSocial = max 0 socialT }
      plans = buildPlans sp t mem1 p burstPulse
      chosen = bestPlan (maximumBy (comparing (asScore . bestPlan)) plans)
      mood = asMood chosen
      decision = Decision (asTurn chosen) (asThrust chosen) mood hunger energy
      mem2 = mem1 { mMood = mood }

  pure (decision, brainM sp t mem2)

--------------------------------------------------------------------------------
-- Организми и свят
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


-- Проверяваме дали рибата се намира сред растителността.
inKelp :: [Plant] -> V -> Bool
inKelp plants (V x y) =
  any covered plants
  where
    covered p =
      abs (x - plantX p) <= 1.8
      && y >= tankH - plantHeight p
      && y <= tankH - 2

-- Точки, към които рибите могат да се насочват за укритие.
plantShelters :: [Plant] -> [V]
plantShelters plants =
  [ V (plantX p) (tankH - plantHeight p * 0.55)
  | p <- plants
  ]

--------------------------------------------------------------------------------
-- Жизнен цикъл на растенията
--------------------------------------------------------------------------------

updatePlants :: Double -> [Plant] -> RandM [Plant]
updatePlants dt plants = do

  let crowding p =
        length
          [ q
          | q <- plants
          , q /= p
          , abs (plantX p - plantX q) < 4.5
          ]

      grow p =
        let neighbours = fromIntegral (crowding p)

            health' =
              max 0.05
              (min 1
                (plantHealth p + dt * (0.004 - neighbours * 0.0015)))

            height' =
              min 5.2
                 (plantHeight p + dt * 0.025 * health')

        in p
          { plantHeight = height'
          , plantHealth = health'
          , plantAge = plantAge p + dt
          }

      grown =
        [ p'
        | p <- plants
        , let p' = grow p
        , plantHealth p' > 0.08
        , plantAge p' < 260
        ]

      mature =
        [ p
        | p <- grown
        , plantAge p > 18
        , plantHeight p > 3.5
        , plantHealth p > 0.65
        ]

  r <- randM
  offset <- randRange (-4.5) 4.5

  if r < dt * 0.025
     && length grown < 18
     && not (null mature)
    then do

      indexRandom <- randRange 0 (fromIntegral (length mature))
      let index = min (length mature - 1) (floor indexRandom)
          parent = mature !! index

          seedX =
            max 3
            (min (tankW - 3) (plantX parent + offset))

          seed =
            Plant seedX 0.8 0.65 0

      pure (seed : grown)

    else
      pure grown

initSpine :: V -> Double -> Int -> [V]
initSpine pos hdg n = [pos ^-^ V (fromIntegral i * 0.72 * cos hdg) (fromIntegral i * 0.36 * sin hdg) | i <- [1..n]]

spawnWithTraits :: Int -> Species -> Traits -> Int -> V -> RandM Fish
spawnWithTraits ident sp tr genNum pos = do
  a <- randM
  b <- randM
  c <- randM
  hdg <- randRange (-pi) pi
  let hunger = 0.14 + 0.30 * c
      curiosity = 0.20 + 0.80 * a
      life = case sp of Minnow -> 95; Goldfish -> 125; Predator -> 175
      energy = 0.72 + 0.25 * b
      segs = case sp of Minnow -> 2; Goldfish -> 3; Predator -> 5
      body = Body pos (V 0 0) hdg 0 (initSpine pos hdg segs)
      mem = Mem hunger energy Wander pos 0 0 curiosity 0
  pure (Fish ident sp tr genNum (brainM sp tr mem) body
             Wander hunger energy 0 life (9 + 18 * c))

spawnRandom :: Int -> Species -> RandM Fish
spawnRandom ident sp = do
  rx <- randRange 5 (tankW - 5)
  ry <- randRange 4 (tankH - 5)
  spawnWithTraits ident sp (baseTraits sp) 1 (V rx ry)

initialFish :: [(Int, Species)]
initialFish =
  zip [1..] (replicate 5 Minnow ++ replicate 2 Goldfish ++ [Predator])

initWorld :: Word64 -> World
initWorld seed =
  let (fs, g1) = runRandM (mapM (uncurry spawnRandom) initialFish) (Gen seed)
      food = [Food (V (7 + fromIntegral i * 6.5) (4 + fromIntegral (i `mod` 4) * 3)) 48 | i <- [0..10 :: Int]]
      plants =
        [ Plant (fromIntegral x) h 0.9 0
        | (x, h) <- zip kelpColumns
            [3.0, 3.8, 2.8, 4.0, 3.4, 3.0]
        ]
  in World fs food [] plants g1 0 (length fs + 1) 0 0 1

nearest :: V -> Double -> [V] -> Maybe V
nearest pos radius vs = case [(dist pos v, v) | v <- vs, dist pos v < radius] of
  [] -> Nothing
  xs -> Just (snd (minimumBy (comparing fst) xs))

centroid :: [V] -> Maybe V
centroid [] = Nothing
centroid vs = Just ((1 / fromIntegral (length vs)) *^ foldr (^+^) (V 0 0) vs)

avgHeading :: [Double] -> Maybe Double
avgHeading [] = Nothing
avgHeading hs =
  let sx = sum (map cos hs)
      sy = sum (map sin hs)
  in Just (atan2 sy sx)

isPreyFor :: Species -> Species -> Bool
isPreyFor Predator Minnow   = True
isPreyFor Predator Goldfish = True
isPreyFor _ _               = False

canEatFood :: Species -> Bool
canEatFood Minnow   = True
canEatFood Goldfish = True
canEatFood Predator = False

currentAt :: Double -> V -> V
currentAt t (V _ y) =
  let depthFactor = max 0.15 (1.0 - y / tankH)
  in V (0.55 * depthFactor * sin (t * 0.35 + y * 0.2)) 0

stepFish :: Double -> Double -> [Fish] -> [Food] -> [Plant] -> Fish -> RandM Fish
stepFish wTime dt allFish food plants f = do
  let t = fTraits f
      b = fBody f
      pos = bPos b
      others = [o | o <- allFish, fId o /= fId f]

      visibleToPredator o =
        let effSight = if inKelp plants (bPos (fBody o)) then sight t * 0.45 else sight t
        in dist pos (bPos (fBody o)) < effSight

      prey = [o | o <- others, isPreyFor (fSpecies f) (fSpecies o), visibleToPredator o]
      hunters = [o | o <- others, isPreyFor (fSpecies o) (fSpecies f)]
      school = [o | o <- others, fSpecies o == fSpecies f, dist pos (bPos (fBody o)) < 18]
      tooClose = [o | o <- others, dist pos (bPos (fBody o)) < 4.5]

      -- Отдалечаване (separation) от твърде близки съседи
      sepVec = foldr (^+^) (V 0 0)
        [ let d = pos ^-^ bPos (fBody o)
              mag = dist pos (bPos (fBody o))
          in if mag < 1e-5 then V 0 0 else ((4.5 - mag) / 4.5) *^ unit d
        | o <- tooClose ]

      foodPositions = [v | Food v _ <- food]
      foodTarget = if canEatFood (fSpecies f) then nearest pos (sight t) foodPositions else Nothing
      preyTarget = nearest pos (sight t) (map (bPos . fBody) prey)
      threat = nearest pos (fearRadius t) (map (bPos . fBody) hunters)
      shelter = nearest pos (sight t * 1.1) (plantShelters plants)
      flockCo = centroid (map (bPos . fBody) school)
      flockHd = avgHeading (map (bHeading . fBody) school)

      ateFood = canEatFood (fSpecies f) && fHunger f > 0.25 &&
                any (\(Food v _) -> dist pos v < reach t) food
      atePrey = fSpecies f == Predator && fHunger f > 0.25 &&
                any (\o -> dist pos (bPos (fBody o)) < reach t) prey

      p = Percept pos (bVel b) (bHeading b) dt foodTarget preyTarget threat
                  shelter flockCo sepVec flockHd (inKelp plants pos) (ateFood || atePrey)

  (dec, brain') <- runBrainM (fBrain f) p

  let ctrl = Control (dTurn dec) (dThrust dec)
      body' = stepBody dt (turnRate t) (currentAt wTime pos) ctrl b

  pure $ f { fBody   = body'
           , fBrain  = brain'
           , fMood   = dMood dec
           , fHunger = dHunger dec
           , fEnergy = dEnergy dec
           , fAge    = fAge f + dt
           , fBreed  = max 0 (fBreed f - dt)
           }

--------------------------------------------------------------------------------
-- Общ цикъл на екосистемата
--------------------------------------------------------------------------------


step :: Double -> World -> World
step dt w =
  let old = wFish w
      (moved, g1) =
        runRandM
          (mapM (stepFish (wTime w) dt old (wFood w) (wPlants w)) old)
          (wGen w)


      hungryPredators = [h | h <- old, fSpecies h == Predator, fHunger h > 0.25]
      caughtIds =
        [ fId f | f <- old, fSpecies f /= Predator
                , any (\h -> dist (bPos (fBody f)) (bPos (fBody h)) < reach (fTraits h)) hungryPredators ]
      foodEaten (Food v _) =
        any (\f -> canEatFood (fSpecies f) && fHunger f > 0.25 &&
                   dist (bPos (fBody f)) v < reach (fTraits f)) old

      dead f = fAge f > fLife f || (fHunger f > 0.985 && fEnergy f < 0.06)
      survivors = [f | f <- moved, fId f `notElem` caughtIds, not (dead f)]
      deathsNow = length moved - length survivors

      fall (Food (V x y) ttl) =
        let x' = max 3 (min (tankW - 3) (x + 0.35 * dt * sin (wTime w + y)))
        in Food (V x' (min (tankH - 4) (y + 1.35 * dt))) (ttl - dt)
      food1 = [fall fd | fd@(Food _ ttl) <- wFood w, not (foodEaten fd), ttl > 0]

      eligible f = fHunger f < 0.32 && fEnergy f > 0.52 && fAge f > 12 && fBreed f <= 0
      candidates =
        [ (a, b) | (i, a) <- zip [0::Int ..] survivors
                 , b <- drop (i + 1) survivors
                 , fSpecies a == fSpecies b
                 , eligible a, eligible b
                 , dist (bPos (fBody a)) (bPos (fBody b)) < 7.5 ]
      room = max 0 (maxPop - length survivors)
      pairs = take room (pickPairs candidates)

      ((babies, nextId1, maxG1), g2) =
        runRandM
          (makeBabies pairs (wNextId w) (wMaxGen w))
          g1

      (plants1, g3) =
        runRandM (updatePlants dt (wPlants w)) g2

      parentIds = concat [[fId a, fId b] | (a, b) <- pairs]
      survivors' =
        map (\f -> if fId f `elem` parentIds
                     then f { fBreed = 24 }
                     else f)
            survivors

      ((alive, nextId2), g4) =
        runRandM (emergencySeed (survivors' ++ babies) nextId1) g3

      ((food2, bubbles), g5) =
        runRandM
          (updateEnvironment dt (wTime w) food1 (wBubbles w))
          g4

  in w { wFish    = alive
       , wFood    = food2
       , wBubbles = bubbles
       , wPlants  = plants1
       , wGen     = g5
       , wTime    = wTime w + dt
       , wNextId  = nextId2
       , wBirths  = wBirths w + length babies
       , wDeaths  = wDeaths w + deathsNow
       , wMaxGen  = maxG1
       }

pickPairs :: [(Fish, Fish)] -> [(Fish, Fish)]
pickPairs = go []
  where
    go _ [] = []
    go used ((a, b):rest)
      | fId a `elem` used || fId b `elem` used = go used rest
      | otherwise = (a, b) : go (fId a : fId b : used) rest

makeBabies :: [(Fish, Fish)] -> Int -> Int -> RandM ([Fish], Int, Int)
makeBabies [] nid maxG = pure ([], nid, maxG)
makeBabies ((a, b):rest) nid maxG = do
  childTraits <- inheritTraits (fSpecies a) (fTraits a) (fTraits b)
  let childGen = max (fGenNum a) (fGenNum b) + 1
  baby <- spawnWithTraits nid (fSpecies a) childTraits childGen (bPos (fBody a))
  (bs, nid2, maxG2) <- makeBabies rest (nid + 1) (max maxG childGen)
  pure (baby : bs, nid2, maxG2)

emergencySeed :: [Fish] -> Int -> RandM ([Fish], Int)
emergencySeed fs0 nid0 = go fs0 nid0 [Minnow, Goldfish, Predator]
  where
    go acc nid []
      = pure (acc, nid)

    go acc nid (sp:rest)
      | length acc >= maxPop
          = pure (acc, nid)

      | any (\f -> fSpecies f == sp) acc
          = go acc nid rest

      | otherwise = do
          f <- spawnRandom nid sp
          go (f : acc) (nid + 1) rest

updateEnvironment :: Double -> Double -> [Food] -> [V] -> RandM ([Food], [V])
updateEnvironment dt _ food1 bubbles0 = do
  rFood <- randM
  rxFood <- randRange 3 (tankW - 3)
  let food2 = if rFood < dt * 0.42 && length food1 < 14
              then Food (V rxFood 1) 58 : food1
              else food1
  rBub <- randM
  rxBub <- randRange 4 (tankW - 4)
  let risen = [V x (y - 3.0 * dt) | V x y <- bubbles0, y > 1]
      bubbles1 = if rBub < dt * 0.65
                 then V rxBub (tankH - 3) : risen
                 else risen
  pure (food2, bubbles1)

--------------------------------------------------------------------------------
-- 2 & 3. Плавен завой на спрайта + опашка, свързана със скоростта
--------------------------------------------------------------------------------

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

main :: IO ()
main = do
  mode <- parseMode <$> getArgs
  hSetBuffering stdout (BlockBuffering Nothing)
  seed <- getMonotonicTimeNSec
  t0 <- getMonotonicTimeNSec
  putStr ("\ESC[2J\ESC[H\ESC[?25l" ++ skyBlue)
  loop mode (initWorld seed) t0 `finally`
    (putStr (resetColor ++ "\ESC[?25h\n") >> hFlush stdout)