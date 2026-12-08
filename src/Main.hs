{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFunctor #-}
-- Kleisli <@)))>< — максимална версия в един файл (само base + array).
-- Компилация: ghc -O2 Kleisli.hs -o kleisli
-- Стартиране: ./kleisli   (Ctrl-C за изход)
module Main where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (ap, liftM)
import Data.Array (Array, accumArray, (!))
import Data.Bits (shiftR, xor)
import Data.List (maximumBy, minimumBy)
import Data.Ord (comparing)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO

--------------------------------------------------------------------------------
-- Цветове (256-цветова ANSI палитра)
--------------------------------------------------------------------------------

skyBlue, seaGreen, coralRed, goldTint, dimGray, resetColor :: String
skyBlue    = "\ESC[38;5;117m"
seaGreen   = "\ESC[38;5;78m"
coralRed   = "\ESC[38;5;203m"
goldTint   = "\ESC[38;5;221m"
dimGray    = "\ESC[38;5;244m"
resetColor = "\ESC[0m"

--------------------------------------------------------------------------------
-- Минимална чиста монада State за Клайсли стрелките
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
-- Вектори и геометрия (с корекция за пропорциите на терминалните клетки)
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

limitV :: Double -> V -> V
limitV m v = let n = len v in if n > m then (m / n) *^ v else v

-- Терминалните клетки са ~2x по-високи от широки
dist :: V -> V -> Double
dist (V x y) (V a b) = sqrt ((x - a) * (x - a) + 4 * (y - b) * (y - b))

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
-- Параметри на аквариума
--------------------------------------------------------------------------------

cols, rows :: Int
cols = 80
rows = 24

tankW, tankH :: Double
tankW = fromIntegral cols
tankH = fromIntegral rows

frameMicros :: Int
frameMicros = 33000

-- Общ таван на популацията и отделен таван за хищниците
maxPop, maxPredators :: Int
maxPop = 34
maxPredators = 3

kelpColumns :: [Int]
kelpColumns = [6, 15, 27, 41, 55, 69]

--------------------------------------------------------------------------------
-- Видове, настроения и еволюиращ геном (Traits)
--------------------------------------------------------------------------------

data Species = Minnow | Goldfish | Predator deriving (Eq, Show)
data Mood = Wander | Feed | Hunt | Flee | Hide | Rest | Social deriving (Eq, Show)

-- Traits е едновременно фенотип и геном, който се наследява с мутации
data Traits = Traits
  { maxSpeed   :: !Double
  , maxForce   :: !Double
  , hungerRate :: !Double
  , sight      :: !Double
  , fearRadius :: !Double
  , reach      :: !Double
  , boldness   :: !Double   -- склонност към риск vs. търсене на укритие
  } deriving (Eq, Show)

baseTraits :: Species -> Traits
baseTraits Minnow   = Traits 9.2 28.0 0.042 21.0 14.0 2.0 0.45
baseTraits Goldfish = Traits 7.2 21.0 0.034 25.0 17.0 2.4 0.35
baseTraits Predator = Traits 6.8 17.5 0.024 32.0 0.0  3.8 0.80

-- Енергиен данък за по-висока скорост и по-далечно зрение (еволюционен компромис)
metabolicCost :: Traits -> Double
metabolicCost t =
  0.022 + 0.0018 * maxSpeed t + 0.00045 * sight t

mutate :: Double -> Double -> Double -> RandM Double
mutate lo hi val = do
  delta <- randRange (-0.12) 0.12
  let scaled = val * (1.0 + delta)
  pure (max lo (min hi scaled))

inheritTraits :: Species -> Traits -> Traits -> RandM Traits
inheritTraits sp a b = do
  let mix x y = (x + y) * 0.5
  spd <- mutate 4.5 13.0 (mix (maxSpeed a) (maxSpeed b))
  frc <- mutate 10.0 38.0 (mix (maxForce a) (maxForce b))
  hng <- mutate 0.015 0.075 (mix (hungerRate a) (hungerRate b))
  sgt <- mutate 12.0 42.0 (mix (sight a) (sight b))
  fer <- if sp == Predator
         then pure 0
         else mutate 8.0 26.0 (mix (fearRadius a) (fearRadius b))
  rch <- pure (reach (baseTraits sp))
  bld <- mutate 0.05 0.95 (mix (boldness a) (boldness b))
  pure (Traits spd frc hng sgt fer rch bld)

speciesGlyph :: Species -> Bool -> String
speciesGlyph Minnow True    = "><>"
speciesGlyph Minnow False   = "<><"
speciesGlyph Goldfish True  = "><(((o>"
speciesGlyph Goldfish False = "<o)))><"
speciesGlyph Predator True  = "><((((((o>"
speciesGlyph Predator False = "<o))))))><"

--------------------------------------------------------------------------------
-- Дърво на решения (Cofree-структура) + Клайсли мозък (BrainM)
--------------------------------------------------------------------------------

-- Cofree-подобно дърво: оценка на текущия ход + разклонения към следващи ходове
data Cofree f a = a :< f (Cofree f a) deriving Functor

data ActionStep = ActionStep
  { asMood  :: !Mood
  , asForce :: !V
  , asScore :: !Double
  }

type PlanTree = Cofree [] ActionStep

-- Свиване (катаморфизъм) на дървото: най-добрата оценка по пътя надолу
bestPlan :: PlanTree -> ActionStep
bestPlan (root :< []) = root
bestPlan (root :< branches) =
  let childBest = maximumBy (comparing asScore) (map bestPlan branches)
  in root { asScore = asScore root + 0.55 * asScore childBest }

-- Мозъкът е Клайсли стрелка: Percept -> m (Decision, BrainM m)
newtype BrainM m = BrainM { runBrainM :: Percept -> m (Decision, BrainM m) }

data Percept = Percept
  { pPos     :: !V
  , pVel     :: !V
  , pDt      :: !Double
  , pFood    :: !(Maybe V)
  , pPrey    :: !(Maybe V)
  , pThreat  :: !(Maybe V)
  , pShelter :: !(Maybe V)
  , pMates   :: !(Maybe V)
  , pInKelp  :: !Bool
  , pAte     :: !Bool
  }

data Decision = Decision
  { dForce  :: !V
  , dMood   :: !Mood
  , dHunger :: !Double
  , dEnergy :: !Double
  }

data Mem = Mem
  { mHunger  :: !Double
  , mEnergy  :: !Double
  , mMood    :: !Mood
  , mGoal    :: !V
  , mTimer   :: !Double
  , mCurious :: !Double
  , mSocial  :: !Double
  }

wallForce :: V -> V
wallForce (V x y) = V (edge x 5 (tankW - 5)) (edge y 3 (tankH - 4))
  where edge v lo hi = 7.5 * (max 0 (lo - v) - max 0 (v - hi))

-- Построява 2-стъпково дърво на плановете и избира най-добрата стратегия
buildPlans :: Species -> Traits -> Mem -> Percept -> [PlanTree]
buildPlans sp t m p =
  let steerTo target spd = limitV (maxForce t) (spd *^ unit (target ^-^ pPos p) ^-^ pVel p)
      steerAway target spd = steerTo (pPos p ^+^ (pPos p ^-^ target)) spd
      cruise = (0.36 + 0.20 * mCurious m) * maxSpeed t
      social = maybe (V 0 0) (\c -> 0.42 *^ steerTo c cruise) (pMates p)

      fleePlan = case pThreat p of
        Nothing -> []
        Just th ->
          let d = dist (pPos p) th
              urgency = (fearRadius t - d + 4) * 3.0
              f = steerAway th (1.28 * maxSpeed t)
              followUp = case pShelter p of
                Nothing -> []
                Just sh -> [ActionStep Hide (steerTo sh (1.15 * maxSpeed t)) (urgency * 0.8) :< []]
          in [ActionStep Flee f urgency :< followUp]

      hidePlan = case (pThreat p, pShelter p) of
        (Just th, Just sh) ->
          let safety = (1.0 - boldness t) * 26.0 + if pInKelp p then 14.0 else 0.0
              f = if pInKelp p then (-1.8) *^ pVel p else steerTo sh (1.18 * maxSpeed t)
              next = [ActionStep Flee (steerAway th (1.25 * maxSpeed t)) 10.0 :< []]
          in [ActionStep Hide f safety :< next]
        _ -> []

      huntPlan = case (sp == Predator, pPrey p) of
        (True, Just pr) | mHunger m > 0.25 ->
          let d = dist (pPos p) pr
              drive = mHunger m * 42.0 - d * 0.45
              f = steerTo pr (1.15 * maxSpeed t)
              burst = [ActionStep Hunt (steerTo pr (1.25 * maxSpeed t)) (drive * 0.7) :< []]
          in [ActionStep Hunt f drive :< burst]
        _ -> []

      feedPlan = case (sp /= Predator, pFood p) of
        (True, Just fd) | mHunger m > 0.25 ->
          let d = dist (pPos p) fd
              drive = mHunger m * 36.0 - d * 0.4
              f = steerTo fd (0.98 * maxSpeed t)
          in [ActionStep Feed f drive :< []]
        _ -> []

      restPlan =
        let need = if (mMood m == Rest && mEnergy m < 0.72) || mEnergy m < 0.14
                   then (1.0 - mEnergy m) * 40.0
                   else 0.0
        in if need > 0 then [ActionStep Rest ((-2.2) *^ pVel p) need :< []] else []

      wanderMood = if mSocial m > 0 && maybe False (const True) (pMates p) then Social else Wander
      wanderForce = case wanderMood of
        Social -> steerTo (mGoal m) (0.26 * maxSpeed t) ^+^ social
        _      -> steerTo (mGoal m) cruise ^+^ social
      basePlan = [ActionStep wanderMood wanderForce 8.0 :< []]

  in fleePlan ++ hidePlan ++ huntPlan ++ feedPlan ++ restPlan ++ basePlan

brainM :: Species -> Traits -> Mem -> BrainM RandM
brainM sp t m = BrainM $ \p -> do
  let dt = pDt p
      speed = len (pVel p)
      resting = mMood m == Rest
      hasMates = maybe False (const True) (pMates p)

      hunger
        | pAte p = max 0 (mHunger m - if sp == Predator then 0.58 else 0.50)
        | otherwise = min 1 (mHunger m + hungerRate t * dt)

      energy
        | resting = min 1 (mEnergy m + 0.17 * dt)
        | otherwise = max 0 (mEnergy m - metabolicCost t * dt * (0.4 + speed / maxSpeed t))

  reached <- pure (dist (pPos p) (mGoal m) < 3.0)
  (goal, timer) <-
    if reached || mTimer m <= 0
      then do
        gx <- randRange 4 (tankW - 4)
        gy <- randRange 3 (tankH - 4)
        tm <- randRange 3.0 9.5
        pure (V gx gy, tm)
      else pure (mGoal m, mTimer m - dt)

  rSocial <- randM
  let socialT
        | mMood m == Social               = mSocial m - dt
        | hasMates && rSocial < dt * 0.45 = 3.2
        | otherwise                       = 0

      mem1 = m { mHunger = hunger, mEnergy = energy, mGoal = goal
               , mTimer = timer, mSocial = max 0 socialT }
      chosen = bestPlan (maximumBy (comparing (asScore . bestPlan)) (buildPlans sp t mem1 p))
      mood = asMood chosen
      force = asForce chosen ^+^ wallForce (pPos p)
      decision = Decision force mood hunger energy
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
  , fPos     :: !V
  , fVel     :: !V
  , fMood    :: !Mood
  , fHunger  :: !Double
  , fEnergy  :: !Double
  , fAge     :: !Double
  , fLife    :: !Double
  , fBreed   :: !Double
  , fRight   :: !Bool
  }

data Food = Food !V !Double

data World = World
  { wFish      :: [Fish]
  , wFood      :: [Food]
  , wBubbles   :: [V]
  , wGen       :: !Gen
  , wTime      :: !Double
  , wNextId    :: !Int
  , wBirths    :: !Int
  , wDeaths    :: !Int
  , wMaxGen    :: !Int
  }

inKelp :: V -> Bool
inKelp (V x y) =
  round y >= rows - 5 && any (\kc -> abs (round x - kc) <= 1) kelpColumns

kelpCenters :: [V]
kelpCenters = [V (fromIntegral kc) (tankH - 2.5) | kc <- kelpColumns]

spawnWithTraits :: Int -> Species -> Traits -> Int -> V -> RandM Fish
spawnWithTraits ident sp tr genNum pos = do
  a <- randM
  b <- randM
  c <- randM
  let hunger = 0.14 + 0.30 * c
      curiosity = 0.20 + 0.80 * a
      life = case sp of Minnow -> 95; Goldfish -> 125; Predator -> 175
      energy = 0.72 + 0.25 * b
      mem = Mem hunger energy Wander pos 0 curiosity 0
  pure (Fish ident sp tr genNum (brainM sp tr mem) pos (V 0 0)
             Wander hunger energy 0 life (9 + 18 * c) True)

spawnRandom :: Int -> Species -> RandM Fish
spawnRandom ident sp = do
  rx <- randRange 5 (tankW - 5)
  ry <- randRange 4 (tankH - 5)
  spawnWithTraits ident sp (baseTraits sp) 1 (V rx ry)

initialFish :: [(Int, Species)]
initialFish = zip [1..] (replicate 8 Minnow ++ replicate 4 Goldfish ++ [Predator])

initWorld :: Word64 -> World
initWorld seed =
  let (fs, g1) = runRandM (mapM (uncurry spawnRandom) initialFish) (Gen seed)
      food = [Food (V (7 + fromIntegral i * 6.5) (4 + fromIntegral (i `mod` 4) * 3)) 48 | i <- [0..10 :: Int]]
  in World fs food [] g1 0 (length fs + 1) 0 0 1

nearest :: V -> Double -> [V] -> Maybe V
nearest pos radius vs = case [(dist pos v, v) | v <- vs, dist pos v < radius] of
  [] -> Nothing
  xs -> Just (snd (minimumBy (comparing fst) xs))

centroid :: [V] -> Maybe V
centroid [] = Nothing
centroid vs = Just ((1 / fromIntegral (length vs)) *^ foldr (^+^) (V 0 0) vs)

isPreyFor :: Species -> Species -> Bool
isPreyFor Predator Minnow   = True
isPreyFor Predator Goldfish = True
isPreyFor _ _               = False

canEatFood :: Species -> Bool
canEatFood Minnow   = True
canEatFood Goldfish = True
canEatFood Predator = False

-- Водно течение: леко синусоидално движение по X, по-силно близо до повърхността
currentAt :: Double -> V -> V
currentAt t (V _ y) =
  let depthFactor = max 0.15 (1.0 - y / tankH)
  in V (0.55 * depthFactor * sin (t * 0.35 + y * 0.2)) 0

stepFish :: Double -> Double -> [Fish] -> [Food] -> Fish -> RandM Fish
stepFish now dt allFish food f = do
  let t = fTraits f
      pos = fPos f
      others = [o | o <- allFish, fId o /= fId f]

      -- Ако плячката е във водораслите, хищникът я вижда от по-близо
      visibleToPredator o =
        let effSight = if inKelp (fPos o) then sight t * 0.45 else sight t
        in dist pos (fPos o) < effSight

      prey = [o | o <- others, isPreyFor (fSpecies f) (fSpecies o), visibleToPredator o]
      hunters = [o | o <- others, isPreyFor (fSpecies o) (fSpecies f)]
      friends = [o | o <- others, fSpecies o == fSpecies f, dist pos (fPos o) < 18]

      foodPositions = [v | Food v _ <- food]
      foodTarget = if canEatFood (fSpecies f) then nearest pos (sight t) foodPositions else Nothing
      preyTarget = nearest pos (sight t) (map fPos prey)
      threat = nearest pos (fearRadius t) (map fPos hunters)
      shelter = nearest pos (sight t * 1.1) kelpCenters
      mates = centroid (map fPos friends)

      ateFood = canEatFood (fSpecies f) && fHunger f > 0.25 &&
                any (\(Food v _) -> dist pos v < reach t) food
      atePrey = fSpecies f == Predator && fHunger f > 0.25 &&
                any (\o -> dist pos (fPos o) < reach t) prey

      p = Percept pos (fVel f) dt foodTarget preyTarget threat shelter mates
                  (inKelp pos) (ateFood || atePrey)

  (dec, brain') <- runBrainM (fBrain f) p

  let drift = currentAt now pos
      vel1 = limitV (1.25 * maxSpeed t) (fVel f ^+^ dt *^ (dForce dec ^+^ drift))
      V vx vy = vel1
      V nx ny = pos ^+^ V (dt * vx) (0.5 * dt * vy)
      clamp lo hi x v
        | x < lo    = (lo, abs v * 0.45)
        | x > hi    = (hi, negate (abs v) * 0.45)
        | otherwise = (x, v)
      (x, vx') = clamp 2 (tankW - 2) nx vx
      (y, vy') = clamp 2 (tankH - 4) ny vy

  pure $ f { fPos    = V x y
           , fVel    = V vx' vy'
           , fBrain  = brain'
           , fMood   = dMood dec
           , fHunger = dHunger dec
           , fEnergy = dEnergy dec
           , fAge    = fAge f + dt
           , fBreed  = max 0 (fBreed f - dt)
           , fRight  = if abs vx' > 0.25 then vx' > 0 else fRight f
           }

--------------------------------------------------------------------------------
-- Общ цикъл на екосистемата
--------------------------------------------------------------------------------

step :: Double -> World -> World
step dt w =
  let old = wFish w
      (moved, g1) = runRandM (mapM (stepFish (wTime w) dt old (wFood w)) old) (wGen w)

      -- Улов и хранене се изчисляват спрямо състоянието ПРЕДИ хода
      hungryPredators = [h | h <- old, fSpecies h == Predator, fHunger h > 0.25]
      caughtIds =
        [ fId f | f <- old, fSpecies f /= Predator
                , any (\h -> dist (fPos f) (fPos h) < reach (fTraits h)) hungryPredators ]
      foodEaten (Food v _) =
        any (\f -> canEatFood (fSpecies f) && fHunger f > 0.25 &&
                   dist (fPos f) v < reach (fTraits f)) old

      dead f = fAge f > fLife f || (fHunger f > 0.985 && fEnergy f < 0.06)
      survivors = [f | f <- moved, fId f `notElem` caughtIds, not (dead f)]
      deathsNow = length moved - length survivors

      -- Падаща храна с леко люлеене от течението
      fall (Food (V x y) ttl) =
        let x' = max 3 (min (tankW - 3) (x + 0.35 * dt * sin (wTime w + y)))
        in Food (V x' (min (tankH - 4) (y + 1.35 * dt))) (ttl - dt)
      food1 = [fall fd | fd@(Food _ ttl) <- wFood w, not (foodEaten fd), ttl > 0]

      -- Размножаване с наследяване и мутации; хищниците имат отделен таван
      eligible f = fHunger f < 0.32 && fEnergy f > 0.52 && fAge f > 12 && fBreed f <= 0
      candidates =
        [ (a, b) | (i, a) <- zip [0::Int ..] survivors
                 , b <- drop (i + 1) survivors
                 , fSpecies a == fSpecies b
                 , eligible a, eligible b
                 , dist (fPos a) (fPos b) < 7.5 ]
      room = max 0 (maxPop - length survivors)
      predatorCount = length [f | f <- survivors, fSpecies f == Predator]
      predRoom = max 0 (maxPredators - predatorCount)
      allPairs = pickPairs candidates
      preyPairs = [pr | pr@(a, _) <- allPairs, fSpecies a /= Predator]
      predPairs = take predRoom [pr | pr@(a, _) <- allPairs, fSpecies a == Predator]
      pairs = take room (preyPairs ++ predPairs)

      ((babies, nextId1, maxG1), g2) =
        runRandM (makeBabies pairs (wNextId w) (wMaxGen w)) g1

      parentIds = concat [[fId a, fId b] | (a, b) <- pairs]
      survivors' = map (\f -> if fId f `elem` parentIds then f { fBreed = 24 } else f) survivors

      -- Аварийно попълване САМО при пълно изчезване на вид
      ((alive, nextId2), g3) = runRandM (emergencySeed (survivors' ++ babies) nextId1) g2

      -- Нова храна и мехурчета
      ((food2, bubbles), g4) = runRandM (updateEnvironment dt (wTime w) food1 (wBubbles w)) g3

  in w { wFish    = alive
       , wFood    = food2
       , wBubbles = bubbles
       , wGen     = g4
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
  baby <- spawnWithTraits nid (fSpecies a) childTraits childGen (fPos a)
  (bs, nid2, maxG2) <- makeBabies rest (nid + 1) (max maxG childGen)
  pure (baby : bs, nid2, maxG2)

emergencySeed :: [Fish] -> Int -> RandM ([Fish], Int)
emergencySeed fs0 nid0 = go fs0 nid0 [Minnow, Goldfish, Predator]
  where
    go acc nid [] = pure (acc, nid)
    go acc nid (sp:rest)
      | any (\f -> fSpecies f == sp) acc = go acc nid rest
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
-- Цветен терминален рендер + еволюционна телеметрия
--------------------------------------------------------------------------------

putAt :: Int -> Int -> String -> [((Int, Int), Char)]
putAt r c s = [ ((r, c + i), ch) | (i, ch) <- zip [0..] s
              , r >= 0, r < rows, c + i >= 0, c + i < cols ]

-- Цветът на клетка (само кодът, без символа)
colorOf :: Int -> Char -> String
colorOf r ch
  | r == 0                          = skyBlue
  | ch `elem` "()" && r >= rows - 5 = seaGreen
  | ch == '*'                       = goldTint
  | ch == '!'                       = coralRed
  | ch `elem` "?z.~o"               = dimGray
  | otherwise                       = skyBlue

-- Праща цветен код само при смяна на цвета (много по-малко байтове на кадър)
colorLine :: [(String, Char)] -> String
colorLine = go ""
  where
    go _ [] = ""
    go cur ((col, ch) : rest)
      | col == cur = ch : go cur rest
      | otherwise  = col ++ (ch : go col rest)

render :: World -> String
render w = unlines (top : body ++ [bottom] ++ map (++ "\ESC[K") status)
  where
    tick = floor (wTime w * 4) :: Int
    top = skyBlue ++ "+" ++ replicate cols '-' ++ "+"
    bottom = skyBlue ++ "+" ++ replicate cols '=' ++ "+"
    surface = [((0, c), if even (c + tick) then '~' else '-') | c <- [0..cols - 1]]
    plants = concat
      [ [((r, c), if even (r + c + tick `div` 3) then '(' else ')') | r <- [rows - 5..rows - 1]]
      | c <- kelpColumns ]
    foodDraw = concat [putAt (round y) (round x) "*" | Food (V x y) _ <- wFood w]
    bubbleDraw = concat [putAt (round y) (round x) "o" | V x y <- wBubbles w]
    fishDraw = concat
      [ let glyph = speciesGlyph (fSpecies f) (fRight f)
            V x y = fPos f
        in putAt (round y) (round x - length glyph `div` 2) glyph
      | f <- wFish w ]
    moodDraw = concat
      [ let V x y = fPos f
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
             (surface ++ plants ++ foodDraw ++ bubbleDraw ++ fishDraw ++ moodDraw)

    body =
      [ skyBlue ++ "|"
          ++ colorLine [ (colorOf r ch, ch) | c <- [0..cols - 1], let ch = canvas ! (r, c) ]
          ++ skyBlue ++ "|"
      | r <- [0..rows - 1] ]

    count sp = length [f | f <- wFish w, fSpecies f == sp]

    -- Средни стойности ПО ВИД (иначе съставът на популацията променя числата)
    avgOf sp sel =
      let xs = [sel (fTraits f) | f <- wFish w, fSpecies f == sp]
      in if null xs then 0 else sum xs / fromIntegral (length xs)

    fmt1 x = show (fromIntegral (round (x * 10) :: Int) / 10.0 :: Double)

    status =
      [ skyBlue ++ " Kleisli <@)))><  |  time " ++ show (floor (wTime w) :: Int) ++ "s"
        ++ "  | minnows " ++ show (count Minnow)
        ++ "  | goldfish " ++ show (count Goldfish)
        ++ "  | predators " ++ show (count Predator)
      , dimGray ++ " gen max " ++ show (wMaxGen w)
        ++ "  | births " ++ show (wBirths w)
        ++ "  | deaths " ++ show (wDeaths w)
      , dimGray ++ " minnow spd " ++ fmt1 (avgOf Minnow maxSpeed)
        ++ " sight " ++ fmt1 (avgOf Minnow sight)
        ++ "  | gold spd " ++ fmt1 (avgOf Goldfish maxSpeed)
        ++ " sight " ++ fmt1 (avgOf Goldfish sight)
        ++ "  | Ctrl-C" ++ resetColor ]

--------------------------------------------------------------------------------
-- Главен цикъл
--------------------------------------------------------------------------------

loop :: World -> Word64 -> IO ()
loop !w !t0 = do
  putStr ("\ESC[H" ++ render w)
  hFlush stdout
  t1 <- getMonotonicTimeNSec
  let spent = fromIntegral (t1 - t0) / 1000 :: Double
  threadDelay (max 0 (frameMicros - round spent))
  t2 <- getMonotonicTimeNSec
  let dt = min 0.08 (fromIntegral (t2 - t0) / 1e9)
  loop (step dt w) t2

main :: IO ()
main = do
  hSetBuffering stdout (BlockBuffering Nothing)
  seed <- getMonotonicTimeNSec
  t0 <- getMonotonicTimeNSec
  putStr ("\ESC[2J\ESC[H\ESC[?25l" ++ skyBlue)
  loop (initWorld seed) t0 `finally`
    (putStr (resetColor ++ "\ESC[?25h\n") >> hFlush stdout)
