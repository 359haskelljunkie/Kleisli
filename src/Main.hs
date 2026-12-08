{-# LANGUAGE BangPatterns #-}
-- myFish v2: малка автономна екосистема в един терминален аквариум.
-- Зависимости: base + array (без външни библиотеки).
-- Компилация: ghc -O2 MyFish2.hs -o myFish
-- Стартиране: ./myFish   (Ctrl-C за изход)
module Main where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Data.Array (Array, accumArray, (!))
import Data.Bits (shiftR, xor)
import Data.List (mapAccumL, minimumBy)
import Data.Ord (comparing)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO

--------------------------------------------------------------------------------
-- Цвят: небесно син (256-цветова палитра, код 117 = #87d7ff).
-- Други нюанси: 111 (по-наситен), 153 (по-бледо), 45 (циан).
-- Истински цвят (ако терминалът го поддържа): "\ESC[38;2;135;206;235m"
--------------------------------------------------------------------------------

skyBlue, resetColor :: String
skyBlue    = "\ESC[38;5;117m"
resetColor = "\ESC[0m"

--------------------------------------------------------------------------------
-- Вектори и геометрия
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
len (V x y) = sqrt (x*x + y*y)

unit :: V -> V
unit v = let n = len v in if n < 1e-9 then V 0 0 else (1/n) *^ v

limitV :: Double -> V -> V
limitV m v = let n = len v in if n > m then (m/n) *^ v else v

-- Клетките са ~2x по-високи от широки: вертикалното разстояние тежи двойно
dist :: V -> V -> Double
dist (V x y) (V a b) = sqrt ((x-a)*(x-a) + 4*(y-b)*(y-b))

--------------------------------------------------------------------------------
-- Собствен генератор на случайни числа (SplitMix64)
--------------------------------------------------------------------------------

newtype Gen = Gen Word64

rand :: Gen -> (Double, Gen)
rand (Gen s) =
  let s' = s + 0x9E3779B97F4A7C15
      z1 = (s' `xor` (s' `shiftR` 30)) * 0xBF58476D1CE4E5B9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
      z3 = z2 `xor` (z2 `shiftR` 31)
  in (fromIntegral (z3 `shiftR` 11) / 9007199254740992, Gen s')

rand3 :: Gen -> ((Double, Double, Double), Gen)
rand3 g0 =
  let (a,g1) = rand g0
      (b,g2) = rand g1
      (c,g3) = rand g2
  in ((a,b,c),g3)

--------------------------------------------------------------------------------
-- Параметри на аквариума
--------------------------------------------------------------------------------

cols, rows :: Int
cols = 76
rows = 22

tankW, tankH :: Double
tankW = fromIntegral cols
tankH = fromIntegral rows

frameMicros :: Int
frameMicros = 33000

-- Таван на популацията и минимален брой "преселници" на вид (против изчезване)
maxPop :: Int
maxPop = 30

minimums :: [(Species, Int)]
minimums = [(Minnow, 3), (Goldfish, 2), (Predator, 1)]

--------------------------------------------------------------------------------
-- Видове, настроения и индивидуални характеристики
--------------------------------------------------------------------------------

data Species = Minnow | Goldfish | Predator deriving (Eq, Show)
data Mood = Wander | Feed | Hunt | Flee | Rest | Social deriving (Eq, Show)

data Traits = Traits
  { maxSpeed   :: !Double
  , maxForce   :: !Double
  , hungerRate :: !Double
  , sight      :: !Double
  , fearRadius :: !Double
  , reach      :: !Double
  , bodySize   :: !Int
  }

traitsOf :: Species -> Traits
traitsOf Minnow   = Traits 9.0 27.0 0.045 20 13 2.0 3
traitsOf Goldfish = Traits 7.0 20.0 0.035 24 16 2.4 5
traitsOf Predator = Traits 6.5 16.0 0.025 31 0  3.8 7

speciesGlyph :: Species -> Bool -> String
speciesGlyph Minnow True    = "><>"
speciesGlyph Minnow False   = "<><"
speciesGlyph Goldfish True  = "><(((o>"
speciesGlyph Goldfish False = "<o)))><"
speciesGlyph Predator True  = "><((((((o>"
speciesGlyph Predator False = "<o))))))><"

--------------------------------------------------------------------------------
-- Коиндуктивен мозък: възприятие -> решение + следващ мозък
--------------------------------------------------------------------------------

data Percept = Percept
  { pPos    :: !V
  , pVel    :: !V
  , pDt     :: !Double
  , pFood   :: !(Maybe V)
  , pPrey   :: !(Maybe V)
  , pThreat :: !(Maybe V)
  , pMates  :: !(Maybe V)
  , pAte    :: !Bool
  , pR1     :: !Double
  , pR2     :: !Double
  , pR3     :: !Double
  }

data Decision = Decision
  { dForce  :: !V
  , dMood   :: !Mood
  , dHunger :: !Double
  , dEnergy :: !Double
  , dGoal   :: !V
  , dTimer  :: !Double
  }

newtype Brain = Brain (Percept -> (Decision, Brain))

data Mem = Mem
  { mHunger  :: !Double
  , mEnergy  :: !Double
  , mMood    :: !Mood
  , mGoal    :: !V
  , mTimer   :: !Double
  , mCurious :: !Double
  , mSocial  :: !Double   -- оставащо време в настроение "Social"
  }

wallForce :: V -> V
wallForce (V x y) = V (edge x 5 (tankW-5)) (edge y 3 (tankH-4))
  where edge v lo hi = 7 * (max 0 (lo-v) - max 0 (v-hi))

brain :: Species -> Mem -> Brain
brain sp m = Brain $ \p ->
  let t = traitsOf sp
      dt = pDt p
      speed = len (pVel p)
      resting = mMood m == Rest
      hasMates = maybe False (const True) (pMates p)
      hunger
        | pAte p = max 0 (mHunger m - if sp == Predator then 0.55 else 0.48)
        | otherwise = min 1 (mHunger m + hungerRate t * dt)
      energy
        | resting = min 1 (mEnergy m + 0.16 * dt)
        | otherwise = max 0 (mEnergy m - 0.035 * dt * speed / maxSpeed t)
      reached = dist (pPos p) (mGoal m) < 3
      (goal,timer)
        | reached || mTimer m <= 0 =
            (V (4 + pR1 p * (tankW-8)) (3 + pR2 p * (tankH-7)), 3 + pR3 p * 7)
        | otherwise = (mGoal m, mTimer m-dt)
      -- Общителността трае няколко секунди, а не мига всеки кадър
      socialT
        | mMood m == Social            = mSocial m - dt
        | hasMates && pR1 p < dt * 0.4 = 3
        | otherwise                    = 0
      mood
        | Just _ <- pThreat p = Flee
        | resting && energy < 0.7 = Rest      -- почива, докато се възстанови
        | energy < 0.13 = Rest
        | sp == Predator && hunger > 0.30 && maybe False (const True) (pPrey p) = Hunt
        | hunger > 0.32 && maybe False (const True) (pFood p) = Feed
        | socialT > 0 && hasMates = Social
        | otherwise = Wander
      steerTo target spd = limitV (maxForce t)
        (spd *^ unit (target ^-^ pPos p) ^-^ pVel p)
      steerAway target spd = steerTo (pPos p ^+^ (pPos p ^-^ target)) spd
      cruise = (0.38 + 0.18*mCurious m) * maxSpeed t
      social = maybe (V 0 0) (\c -> 0.42 *^ steerTo c cruise) (pMates p)
      behavior = case mood of
        Flee   -> maybe (V 0 0) (\v -> steerAway v (1.25*maxSpeed t)) (pThreat p)
        Hunt   -> maybe (V 0 0) (\v -> steerTo v (1.12*maxSpeed t)) (pPrey p)
        Feed   -> maybe (V 0 0) (\v -> steerTo v (0.95*maxSpeed t)) (pFood p)
        Rest   -> (-2.0) *^ pVel p
        Social -> steerTo goal (0.25*maxSpeed t) ^+^ social
        Wander -> steerTo goal cruise ^+^ social
      force = behavior ^+^ wallForce (pPos p)
      decision = Decision force mood hunger energy goal timer
  in (decision, brain sp (Mem hunger energy mood goal timer (mCurious m) (max 0 socialT)))

--------------------------------------------------------------------------------
-- Организми и свят
--------------------------------------------------------------------------------

data Fish = Fish
  { fId       :: !Int
  , fSpecies  :: !Species
  , fPos      :: !V
  , fVel      :: !V
  , fBrain    :: Brain
  , fMood     :: !Mood
  , fHunger   :: !Double
  , fEnergy   :: !Double
  , fAge      :: !Double
  , fLife     :: !Double
  , fBreed    :: !Double
  , fRight    :: !Bool
  }

data Food = Food !V !Double

data World = World
  { wFish    :: [Fish]
  , wFood    :: [Food]
  , wBubbles :: [V]
  , wGen     :: !Gen
  , wTime    :: !Double
  , wNextId  :: !Int
  , wBirths  :: !Int
  , wDeaths  :: !Int
  }

-- Нова риба на зададена позиция
spawnAt :: Int -> Species -> V -> Gen -> (Fish,Gen)
spawnAt ident sp pos g0 =
  let ((a,b,c),g1) = rand3 g0
      hunger = 0.12 + 0.32*c
      curiosity = 0.25 + 0.75*a
      life = case sp of Minnow -> 95; Goldfish -> 125; Predator -> 170
      energy = 0.72 + 0.25*b
      mem = Mem hunger energy Wander pos 0 curiosity 0
  in (Fish ident sp pos (V 0 0) (brain sp mem) Wander hunger energy
        0 life (8+20*c) True, g1)

-- Нова риба на случайна позиция (начално зареждане и преселници)
spawn :: Int -> Species -> Gen -> (Fish,Gen)
spawn ident sp g0 =
  let ((a,b,_),g1) = rand3 g0
      pos = V (5 + a*(tankW-10)) (4 + b*(tankH-9))
  in spawnAt ident sp pos g1

initialFish :: [(Int,Species)]
initialFish = zip [1..] (replicate 8 Minnow ++ replicate 4 Goldfish ++ [Predator])

initWorld :: Word64 -> World
initWorld seed =
  let (g,fs) = mapAccumL (\gen (i,sp) -> let (f,g')=spawn i sp gen in (g',f)) (Gen seed) initialFish
      food = [Food (V (8+fromIntegral i*6) (5+fromIntegral (i `mod` 4)*3)) 45 | i <- [0..9 :: Int]]
  in World fs food [] g 0 (length fs+1) 0 0

nearest :: V -> Double -> [V] -> Maybe V
nearest pos radius vs = case [(dist pos v,v) | v <- vs, dist pos v < radius] of
  [] -> Nothing
  xs -> Just (snd (minimumBy (comparing fst) xs))

centroid :: [V] -> Maybe V
centroid [] = Nothing
centroid vs = Just ((1/fromIntegral (length vs)) *^ foldr (^+^) (V 0 0) vs)

isPreyFor :: Species -> Species -> Bool
isPreyFor Predator Minnow = True
isPreyFor Predator Goldfish = True
isPreyFor _ _ = False

canEatFood :: Species -> Bool
canEatFood Minnow = True
canEatFood Goldfish = True
canEatFood Predator = False

stepFish :: Double -> [Fish] -> [Food] -> Gen -> Fish -> (Gen,Fish)
stepFish dt allFish food g f =
  let t = traitsOf (fSpecies f)
      pos = fPos f
      ((r1,r2,r3),g1) = rand3 g
      others = [o | o <- allFish, fId o /= fId f]
      prey = [o | o <- others, isPreyFor (fSpecies f) (fSpecies o)]
      hunters = [o | o <- others, isPreyFor (fSpecies o) (fSpecies f)]
      friends = [o | o <- others, fSpecies o == fSpecies f, dist pos (fPos o) < 17]
      foodPositions = [v | Food v _ <- food]
      foodTarget = if canEatFood (fSpecies f) then nearest pos (sight t) foodPositions else Nothing
      preyTarget = nearest pos (sight t) (map fPos prey)
      threat = nearest pos (fearRadius t) (map fPos hunters)
      mates = centroid (map fPos friends)
      ateFood = canEatFood (fSpecies f) && fHunger f > 0.25 &&
                any (\(Food v _) -> dist pos v < reach t) food
      atePrey = fSpecies f == Predator && fHunger f > 0.25 &&
                any (\o -> dist pos (fPos o) < reach t) prey
      p = Percept pos (fVel f) dt foodTarget preyTarget threat mates (ateFood || atePrey) r1 r2 r3
      (dec,brain') = case fBrain f of Brain run -> run p
      vel1 = limitV (1.25*maxSpeed t) (fVel f ^+^ dt *^ dForce dec)
      V vx vy = vel1
      V nx ny = pos ^+^ V (dt*vx) (0.5*dt*vy)
      clamp lo hi x v
        | x < lo = (lo,abs v*0.45)
        | x > hi = (hi,negate (abs v)*0.45)
        | otherwise = (x,v)
      (x,vx') = clamp 2 (tankW-2) nx vx
      (y,vy') = clamp 2 (tankH-4) ny vy
      f' = f { fPos=V x y, fVel=V vx' vy', fBrain=brain', fMood=dMood dec
             , fHunger=dHunger dec, fEnergy=dEnergy dec, fAge=fAge f+dt
             , fBreed=max 0 (fBreed f-dt)
             , fRight=if abs vx' > 0.25 then vx'>0 else fRight f }
  in (g1,f')

--------------------------------------------------------------------------------
-- Един общ цикъл на екосистемата
--------------------------------------------------------------------------------

step :: Double -> World -> World
step dt w =
  let old = wFish w
      (g1,moved) = mapAccumL (stepFish dt old (wFood w)) (wGen w) old

      -- Улов и ядене се определят по състоянието ПРЕДИ хода на рибите.
      -- (Мозъкът вече е намалил глада на ядящия, затова проверката по
      -- "moved" би показала, че той не е гладен и плячката оцелява.)
      hungryPredators = [h | h <- old, fSpecies h == Predator, fHunger h > 0.25]
      caughtIds =
        [ fId f | f <- old, fSpecies f /= Predator
                , any (\h -> dist (fPos f) (fPos h) < reach (traitsOf Predator))
                      hungryPredators ]
      foodEaten (Food v _) =
        any (\f -> canEatFood (fSpecies f) && fHunger f > 0.25 &&
                   dist (fPos f) v < reach (traitsOf (fSpecies f))) old

      -- Смърт: плячка, старост или глад с изтощение.
      dead f = fAge f > fLife f || (fHunger f > 0.985 && fEnergy f < 0.08)
      survivors = [f | f <- moved, fId f `notElem` caughtIds, not (dead f)]
      deathsNow = length moved - length survivors

      -- Храната пада до дъното, до което рибите реално стигат (tankH-4).
      fall (Food (V x y) ttl) = Food (V x (min (tankH-4) (y+1.4*dt))) (ttl-dt)
      food1 = [fall fd | fd@(Food _ ttl) <- wFood w, not (foodEaten fd), ttl > 0]
      ((r1,r2,_),g2) = rand3 g1
      food2 | r1 < dt*0.35 && length food1 < 12 = Food (V (3+r2*(tankW-6)) 1) 55 : food1
            | otherwise = food1

      -- Размножаване: най-много едно потомство на риба, с таван на популацията.
      eligible f = fSpecies f /= Predator && fHunger f < 0.30 && fEnergy f > 0.55 &&
                   fAge f > 12 && fBreed f <= 0
      candidates = [(a,b) | (i,a) <- zip [0::Int ..] survivors, b <- drop (i+1) survivors,
                            fSpecies a == fSpecies b, eligible a, eligible b,
                            dist (fPos a) (fPos b) < 7]
      room = max 0 (maxPop - length survivors)
      pairs = take room (pickPairs candidates)
      (g3,babies,nextId1,birthCount) = makeBabies pairs g2 (wNextId w) 0
      parentIds = concat [[fId a, fId b] | (a,b) <- pairs]
      survivors' = map (\f -> if fId f `elem` parentIds then f { fBreed=22 } else f) survivors

      -- Ако някой вид почти е изчезнал, "преплува" нов от съседен аквариум.
      (alive,g4,nextId2) = topUp (survivors' ++ babies) g3 nextId1

      -- Мехурчета излизат близо до дъното и се издигат.
      ((q1,q2,_),g5) = rand3 g4
      risen = [V x (y-3.0*dt) | V x y <- wBubbles w, y>1]
      bubble | q1 < dt*0.65 = V (4+q2*(tankW-8)) (tankH-3) : risen
             | otherwise = risen
  in w { wFish=alive, wFood=food2, wBubbles=bubble
       , wGen=g5, wTime=wTime w+dt, wNextId=nextId2
       , wBirths=wBirths w+birthCount, wDeaths=wDeaths w+deathsNow }

-- От всички подходящи двойки взема такива, в които никоя риба не се повтаря
pickPairs :: [(Fish,Fish)] -> [(Fish,Fish)]
pickPairs = go []
  where
    go _ [] = []
    go used ((a,b):rest)
      | fId a `elem` used || fId b `elem` used = go used rest
      | otherwise = (a,b) : go (fId a : fId b : used) rest

makeBabies :: [(Fish,Fish)] -> Gen -> Int -> Int -> (Gen,[Fish],Int,Int)
makeBabies [] g n count = (g,[],n,count)
makeBabies ((a,_):rest) g n count =
  let (baby,g1) = spawnAt n (fSpecies a) (fPos a) g
      (g2,bs,n2,c2) = makeBabies rest g1 (n+1) (count+1)
  in (g2,baby:bs,n2,c2)

-- Допълва видовете до минималния им брой
topUp :: [Fish] -> Gen -> Int -> ([Fish],Gen,Int)
topUp fs0 g0 n0 = go fs0 g0 n0 minimums
  where
    go acc gen nid [] = (acc,gen,nid)
    go acc gen nid ((sp,need):rest)
      | have >= need = go acc gen nid rest
      | otherwise =
          let (f,gen') = spawn nid sp gen
          in go (f:acc) gen' (nid+1) ((sp,need):rest)
      where have = length [f | f <- acc, fSpecies f == sp]

--------------------------------------------------------------------------------
-- Терминално рисуване: аквариумът е единствената сцена
--------------------------------------------------------------------------------

putAt :: Int -> Int -> String -> [((Int,Int),Char)]
putAt r c s = [((r,c+i),ch) | (i,ch) <- zip [0..] s,
                              r>=0, r<rows, c+i>=0, c+i<cols]

render :: World -> String
render w = unlines (top : body ++ [bottom] ++ map (++ "\ESC[K") status)
  where
    tick = floor (wTime w*4) :: Int
    top = "+" ++ replicate cols '-' ++ "+"
    bottom = "+" ++ replicate cols '=' ++ "+"
    surface = [((0,c),if even (c+tick) then '~' else '-') | c <- [0..cols-1]]
    plants = concat
      [ [((r,c),if even (r+c+tick `div` 3) then '(' else ')') | r <- [rows-4..rows-1]]
      | c <- [5,13,24,39,52,66] ]
    foodDraw = concat [putAt (round y) (round x) "*" | Food (V x y) _ <- wFood w]
    bubbleDraw = concat [putAt (round y) (round x) "o" | V x y <- wBubbles w]
    fishDraw = concat
      [ let glyph=speciesGlyph (fSpecies f) (fRight f)
            V x y=fPos f
        in putAt (round y) (round x-length glyph `div` 2) glyph
      | f <- wFish w ]
    moodDraw = concat
      [ let V x y=fPos f
            mark=case fMood f of Flee -> "!"; Rest -> "z"; Hunt -> "?"; Feed -> "."; _ -> " "
        in putAt (round y-1) (round x) mark
      | f <- wFish w, fMood f `elem` [Flee,Rest,Hunt,Feed] ]
    canvas :: Array (Int,Int) Char
    canvas = accumArray (\_ new -> new) ' ' ((0,0),(rows-1,cols-1))
             (surface++plants++foodDraw++bubbleDraw++fishDraw++moodDraw)
    body = ["|" ++ [canvas!(r,c) | c<-[0..cols-1]] ++ "|" | r<-[0..rows-1]]
    count sp = length [f | f<-wFish w, fSpecies f==sp]
    status =
      [ " myFish  |  time " ++ show (floor (wTime w)::Int) ++ "s"
        ++ "  | minnows " ++ show (count Minnow)
        ++ "  | goldfish " ++ show (count Goldfish)
        ++ "  | predators " ++ show (count Predator)
      , " births " ++ show (wBirths w) ++ "  | deaths " ++ show (wDeaths w)
        ++ "  | food " ++ show (length (wFood w))
        ++ "  | Ctrl-C to leave" ]

--------------------------------------------------------------------------------
-- Главен цикъл
--------------------------------------------------------------------------------

loop :: World -> Word64 -> IO ()
loop !w !t0 = do
  putStr (skyBlue ++ "\ESC[H" ++ render w)
  hFlush stdout
  t1 <- getMonotonicTimeNSec
  let spent = fromIntegral (t1-t0)/1000 :: Double
  threadDelay (max 0 (frameMicros-round spent))
  t2 <- getMonotonicTimeNSec
  let dt = min 0.08 (fromIntegral (t2-t0)/1e9)
  loop (step dt w) t2

main :: IO ()
main = do
  hSetBuffering stdout (BlockBuffering Nothing)
  seed <- getMonotonicTimeNSec
  t0 <- getMonotonicTimeNSec
  putStr ("\ESC[2J\ESC[H\ESC[?25l" ++ skyBlue)
  loop (initWorld seed) t0 `finally`
    (putStr (resetColor ++ "\ESC[?25h\n") >> hFlush stdout)