module Kleisli.Ecosystem where

import Data.List (minimumBy)
import Data.Maybe (isJust)
import Data.Ord (comparing)
import Data.Word (Word64)
import Kleisli.Types
import Kleisli.Geometry
import Kleisli.Brain

-- Рибата е скрита, когато е сред достатъчно високо растение.
inKelp :: [Plant] -> V -> Bool
inKelp plants (V x y) =
  any covered plants
  where
    covered p =
      abs (x - plantX p) <= 1.8
      && y >= tankH - plantHeight p
      && y <= tankH - 2

-- Укрития: само растения, до които рибата реално може да стигне и да се скрие.
plantShelters :: [Plant] -> [V]
plantShelters plants =
  [ V (plantX p) (min swimFloor (tankH - plantHeight p * 0.5))
  | p <- plants
  , plantHeight p >= 2.5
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
              min 4.0
                 (plantHeight p + dt * 0.05 * health')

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
        , plantAge p' < 600
        ]

      mature =
        [ p
        | p <- grown
        , plantAge p > 18
        , plantHeight p > 3.0
        , plantHealth p > 0.65
        ]

  r <- randM
  candidates <- mapM (const (randRange 3 (tankW - 3))) [1 .. 4 :: Int]

  if r < dt * 0.05
     && length grown < maxPlants
     && not (null mature)
    then do
      -- Семето пада на най-"празното" от няколко случайни места
      let gap x = minimum (99 : [abs (x - plantX q) | q <- grown])
          seedX = snd (maximum [(gap x, x) | x <- candidates])
      pure (Plant seedX 0.8 0.65 0 : grown)

    else
      pure grown

--------------------------------------------------------------------------------
-- Медузи и раци
--------------------------------------------------------------------------------

fracPart :: Double -> Double
fracPart x = x - fromIntegral (floor x :: Int)

-- Медузата се свива (тласък нагоре) и после бавно потъва. Към това се
-- добавят бавно колебание на дълбочината и течението на водата.
stepJelly :: Double -> Double -> V -> Jelly -> Jelly
stepJelly dt now (V cx cy) j =
  let phase' = fracPart (jellyPhase j + dt * 0.45)
      pulse = if phase' < 0.35 then -2.4 else 1.29
      target = jellyBase j + 3.5 * sin (2 * pi * now / 50 + jellyBase j)
      vy = pulse + 0.4 * (target - jellyY j) + cy
      vx = jellyDrift j + cx
      nx = jellyX j + dt * vx
      ny = jellyY j + dt * vy
      drift' | nx < 6          = abs (jellyDrift j)
             | nx > tankW - 6  = negate (abs (jellyDrift j))
             | otherwise       = jellyDrift j
  in j { jellyX = max 6 (min (tankW - 6) nx)
       , jellyY = max 3 (min (tankH - 8) ny)
       , jellyPhase = phase'
       , jellyDrift = drift' }

-- Ракът върви към най-близката храна по дъното, иначе се разхожда бавно
stepCrab :: Double -> [Food] -> Crab -> RandM Crab
stepCrab dt food c = do
  r1 <- randM
  r2 <- randM
  let floorFood = [ x | Food (V x y) _ <- food, y >= tankH - 5 ]
      target = case floorFood of
        [] -> Nothing
        xs -> Just (minimumBy (comparing (\x -> abs (x - crabX c))) xs)
      (dir, timer) = case target of
        Just fx | abs (fx - crabX c) > 1.0 -> (signum (fx - crabX c), crabTimer c)
        _ | crabTimer c <= 0 ->
              (if r1 < 0.33 then -1 else if r1 < 0.66 then 0 else 1, 2 + 4 * r2)
          | otherwise -> (crabDir c, crabTimer c - dt)
      speed = if isJust target then 4.0 else 1.2
      nx = crabX c + dir * speed * dt
      (x', dir') | nx < 4         = (4, 1)
                 | nx > tankW - 4 = (tankW - 4, -1)
                 | otherwise      = (nx, dir)
  pure c { crabX = x', crabDir = dir', crabTimer = timer
         , crabStep = crabStep c + abs (dir' * speed) * dt * 1.5 }

--------------------------------------------------------------------------------
-- Раждане на риби и начално състояние
--------------------------------------------------------------------------------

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
      life = case sp of Minnow -> 140; Goldfish -> 190; Predator -> 300
      energy = 0.72 + 0.25 * b
      segs = case sp of Minnow -> 2; Goldfish -> 3; Predator -> 5
      body = Body pos (V 0 0) hdg 0 (initSpine pos hdg segs)
      mem = Mem hunger energy Wander pos 0 0 curiosity 0 0
  pure (Fish ident sp tr genNum (brainM sp tr mem) body
             Wander hunger energy 0 life (6 + 8 * c))

-- Нова риба на случайно място и на случайна възраст (за да не измират наведнъж)
spawnRandom :: Int -> Species -> RandM Fish
spawnRandom ident sp = do
  rx <- randRange 8 (tankW - 8)
  ry <- randRange 4 (tankH - 6)
  frac <- randRange 0 0.5
  f <- spawnWithTraits ident sp (baseTraits sp) 1 (V rx ry)
  pure f { fAge = frac * fLife f }

initialFish :: [(Int, Species)]
initialFish =
  zip [1..] (replicate 8 Minnow ++ replicate 4 Goldfish ++ [Predator])

initWorld :: Word64 -> World
initWorld seed =
  let (fs, g1) = runRandM (mapM (uncurry spawnRandom) initialFish) (Gen seed)
      food = [Food (V (7 + fromIntegral i * 6.5) (4 + fromIntegral (i `mod` 4) * 3)) 48 | i <- [0..10 :: Int]]
      plants =
        [ Plant (fromIntegral x) h 0.9 20
        | (x, h) <- zip kelpColumns
            [2.8, 3.4, 2.6, 3.8, 3.2, 2.8]
        ]
      jellies = [ Jelly 25 8 0 0.4 8, Jelly 58 11 0.5 (-0.35) 11 ]
      crabs = [ Crab 30 1 3 0, Crab 56 (-1) 4 0 ]
  in World fs food [] plants g1 0 (length fs + 1) 0 0 1 jellies crabs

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

-- Течение (клетки/сек по x, редове/сек по y):
--   * по-силно близо до повърхността;
--   * камъните го разбутват встрани близо до дъното;
--   * фонтанът вдига водата нагоре.
currentAt :: Double -> V -> V
currentAt t (V x y) =
  let depthFactor = max 0.15 (1.0 - y / tankH)
      base = 0.55 * depthFactor * sin (t * 0.35 + y * 0.2)
      nearFloor = clampTo 0 1 ((y - (tankH - 9)) / 5)
      rockPush = sum [ 0.6 * exp (negate (((x - r) / 3) ^ (2 :: Int))) * clampTo (-1) 1 ((x - r) / 3)
                     | rc <- rockColumns, let r = fromIntegral rc ]
      up = negate (1.4 * exp (negate (((x - fountainX) / 3.5) ^ (2 :: Int))) * (0.4 + 0.6 * y / tankH))
  in V (base + rockPush * nearFloor) up

stepFish :: Double -> Double -> [Fish] -> [Food] -> [Plant] -> Fish -> RandM Fish
stepFish now dt allFish food plants f = do
  let t = fTraits f
      b = fBody f
      pos = bPos b
      others = [o | o <- allFish, fId o /= fId f]
      d = daylight now

      visibleToPredator o =
        let effSight = if inKelp plants (bPos (fBody o)) then sight t * 0.45 else sight t
        in dist pos (bPos (fBody o)) < effSight

      prey = [o | o <- others, isPreyFor (fSpecies f) (fSpecies o), visibleToPredator o]
      hunters = [o | o <- others, isPreyFor (fSpecies o) (fSpecies f)]
      sameKind = [o | o <- others, fSpecies o == fSpecies f]
      school = [o | o <- sameKind, dist pos (bPos (fBody o)) < 18]
      tooClose = [o | o <- sameKind, dist pos (bPos (fBody o)) < 4.5]

      -- Отдалечаване (separation) от твърде близки рибки от същия вид
      sepVec = foldr (^+^) (V 0 0)
        [ let dv = pos ^-^ bPos (fBody o)
              mag = dist pos (bPos (fBody o))
          in if mag < 1e-5 then V 0 0 else ((4.5 - mag) / 4.5) *^ unit dv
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
      atePrey = fSpecies f == Predator && fHunger f > predatorHungerThreshold d &&
                any (\o -> dist pos (bPos (fBody o)) < reach t) prey

      p = Percept pos (bVel b) (bHeading b) dt foodTarget preyTarget threat
                  shelter flockCo sepVec flockHd (inKelp plants pos) (ateFood || atePrey) d

  (dec, brain') <- runBrainM (fBrain f) p

  let ctrl = Control (dTurn dec) (dThrust dec) (dStartle dec)
      body' = stepBody dt (turnRate t) (maxSpeed t) (currentAt now pos) ctrl b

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
      now = wTime w
      d = daylight now
      (moved, g1) =
        runRandM
          (mapM (stepFish now dt old (wFood w) (wPlants w)) old)
          (wGen w)

      -- Улов и хранене се изчисляват спрямо състоянието ПРЕДИ хода.
      -- Всеки гладен хищник хваща най-много една (най-близката) плячка на удар.
      posOf o = bPos (fBody o)
      hungryPredators = [h | h <- old, fSpecies h == Predator, fHunger h > predatorHungerThreshold d]
      catchOf h =
        case [ (dist (posOf o) (posOf h), fId o)
             | o <- old, fSpecies o /= Predator
             , dist (posOf o) (posOf h) < reach (fTraits h) ] of
          [] -> []
          xs -> [snd (minimumBy (comparing fst) xs)]
      caughtIds = concatMap catchOf hungryPredators
      eatenByFish (Food v _) =
        any (\f -> canEatFood (fSpecies f) && fHunger f > 0.25 &&
                   dist (posOf f) v < reach (fTraits f)) old
      -- ракът чисти храната, паднала на дъното
      eatenByCrab (Food (V x y) _) =
        y >= tankH - 5 && any (\c -> abs (crabX c - x) < 2.0) (wCrabs w)
      foodEaten fd = eatenByFish fd || eatenByCrab fd

      dead f = fAge f > fLife f || (fHunger f > 0.985 && fEnergy f < 0.06)
      survivors = [f | f <- moved, fId f `notElem` caughtIds, not (dead f)]
      deathsNow = length moved - length survivors

      -- Храната пада до дъното (swimFloor), където я достигат и рибите, и ракът
      fall (Food (V x y) ttl) =
        let x' = max 3 (min (tankW - 3) (x + 0.35 * dt * sin (now + y)))
        in Food (V x' (min swimFloor (y + 1.35 * dt))) (ttl - dt)
      food1 = [fall fd | fd@(Food _ ttl) <- wFood w, not (foodEaten fd), ttl > 0]

      -- Размножаване: само пораснали риби; хищниците имат отделен таван
      eligible f = fHunger f < 0.40 && fEnergy f > 0.45 && growthOf f >= 1 && fBreed f <= 0
      candidates =
        [ (a, b) | (i, a) <- zip [0::Int ..] survivors
                 , b <- drop (i + 1) survivors
                 , fSpecies a == fSpecies b
                 , eligible a, eligible b
                 , dist (posOf a) (posOf b) < 9 ]
      room = max 0 (maxPop - length survivors)
      predatorCount = length [f | f <- survivors, fSpecies f == Predator]
      predRoom = max 0 (maxPredators - predatorCount)
      allPairs = pickPairs candidates
      preyPairs = [pr | pr@(a, _) <- allPairs, fSpecies a /= Predator]
      predPairs = take predRoom [pr | pr@(a, _) <- allPairs, fSpecies a == Predator]
      pairs = take room (preyPairs ++ predPairs)

      ((babies, nextId1, maxG1), g2) =
        runRandM
          (makeBabies pairs (wNextId w) (wMaxGen w))
          g1

      (plants1, g3) =
        runRandM (updatePlants dt (wPlants w)) g2

      (crabs1, g4) =
        runRandM (mapM (stepCrab dt (wFood w)) (wCrabs w)) g3

      jellies1 = [ stepJelly dt now (currentAt now (V (jellyX j) (jellyY j))) j | j <- wJellies w ]

      parentIds = concat [[fId a, fId b] | (a, b) <- pairs]
      survivors' =
        map (\f -> if fId f `elem` parentIds
                     then f { fBreed = 12 }
                     else f)
            survivors

      ((alive, nextId2), g5) =
        runRandM (emergencySeed (survivors' ++ babies) nextId1) g4

      ((food2, bubbles), g6) =
        runRandM
          (updateEnvironment dt now food1 (wBubbles w))
          g5

  in w { wFish    = alive
       , wFood    = food2
       , wBubbles = bubbles
       , wPlants  = plants1
       , wGen     = g6
       , wTime    = now + dt
       , wNextId  = nextId2
       , wBirths  = wBirths w + length babies
       , wDeaths  = wDeaths w + deathsNow
       , wMaxGen  = maxG1
       , wJellies = jellies1
       , wCrabs   = crabs1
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

-- Минимален брой на вид: ако падне под него, "преплува" нова риба от съседен
-- аквариум (иначе един самотен екземпляр няма с кого да се размножи).
minimums :: [(Species, Int)]
minimums = [(Minnow, 3), (Goldfish, 3), (Predator, 1)]

emergencySeed :: [Fish] -> Int -> RandM ([Fish], Int)
emergencySeed fs0 nid0 = go fs0 nid0 minimums
  where
    go acc nid [] = pure (acc, nid)
    go acc nid ((sp, need) : rest)
      | length acc >= maxPop = pure (acc, nid)
      | length [f | f <- acc, fSpecies f == sp] >= need = go acc nid rest
      | otherwise = do
          f <- spawnRandom nid sp
          go (f : acc) (nid + 1) ((sp, need) : rest)

updateEnvironment :: Double -> Double -> [Food] -> [V] -> RandM ([Food], [V])
updateEnvironment dt now food1 bubbles0 = do
  rFood <- randM
  rxFood <- randRange 3 (tankW - 3)
  let food2 = if rFood < dt * 1.0 && length food1 < 20
              then Food (V rxFood 1) 58 : food1
              else food1
  rBub <- randM
  rxBub <- randRange 4 (tankW - 4)
  rFount <- randM
  jx <- randRange (-0.8) 0.8
  -- мехурчетата се полюшват; фонтанът пуска непрекъсната струя от дъното
  let risen = [ V (x + dt * 0.6 * sin (now * 2.2 + y)) (y - 3.0 * dt) | V x y <- bubbles0, y > 1 ]
      bubbles1 = if rBub < dt * 0.65
                 then V rxBub (tankH - 3) : risen
                 else risen
      bubbles2 = if rFount < dt * 7 && length bubbles1 < 150
                 then V (fountainX + jx) (tankH - 3.5) : bubbles1
                 else bubbles1
  pure (food2, bubbles2)
