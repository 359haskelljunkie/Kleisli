module Kleisli.Ecosystem where

import Data.List (minimumBy)
import Data.Ord (comparing)
import Data.Word (Word64)
import Kleisli.Types
import Kleisli.Geometry
import Kleisli.Brain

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

