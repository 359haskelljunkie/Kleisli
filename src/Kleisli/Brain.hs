module Kleisli.Brain where

import Data.List (maximumBy)
import Data.Ord (comparing)
import Kleisli.Types
import Kleisli.Geometry

-- Species-specific baseline traits and inheritance.
baseTraits :: Species -> Traits
baseTraits Minnow   = Traits 9.5  5.2 0.042 21.0 14.0 2.0 0.45
baseTraits Goldfish = Traits 7.4  4.0 0.034 25.0 17.0 2.4 0.35
baseTraits Predator = Traits 7.2  3.3 0.020 32.0 0.0  3.8 0.80

-- Скоростта, зрението и маневреността струват енергия (еволюционен компромис)
metabolicCost :: Traits -> Double
metabolicCost t =
  0.007 + 0.0006 * maxSpeed t + 0.00015 * sight t + 0.0004 * turnRate t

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

bestPlan :: PlanTree -> ActionStep
bestPlan (root :< []) = root
bestPlan (root :< branches) =
  let childBest = maximumBy (comparing asScore) (map bestPlan branches)
  in root { asScore = asScore root + 0.55 * asScore childBest }

-- Бягство: при близка заплаха пълен завой встрани и най-силен тласък.
-- (Вторият параметър се пази само за съвместимост с извикващия код.)
fleeTurn :: Double -> Double -> V -> V -> (Double, Double)
fleeTurn heading _trRate pos threat =
  let awayVec = pos ^-^ threat
      awayAngle = atan2 (2 * sndV awayVec) (fstX awayVec)
      diff = normAngle (awayAngle - heading)
  in if dist pos threat < 7.0
       then (if diff >= 0 then 1 else -1, 1.42)
       else (clampTo (-1) 1 (diff / 0.8), 1.22)
  where
    fstX (V x _) = x
    sndV (V _ y) = y

-- Леко "отблъскване" от страничните стени и тавана: смесва завоя на плана със
-- завой навътре, колкото по-близо е рибата до стената. Подът е мек (рибата
-- плъзга по него), затова там няма отблъскване.
wallBlend :: Double -> V -> Double -> Double -> Double
wallBlend tr pos hdg planTurn =
  let V x y = pos
      prox = maximum [ max 0 ((6 - x) / 6), max 0 ((x - (tankW - 6)) / 6), max 0 ((4 - y) / 4) ]
      tx = if x < 6 then x + 10 else if x > tankW - 6 then x - 10 else x
      ty = if y < 4 then y + 5 else y
      w = min 0.9 (prox * 1.2)
  in if prox <= 0 then planTurn
     else (1 - w) * planTurn + w * turnToward hdg tr pos (V tx ty)

buildPlans :: Species -> Traits -> Mem -> Percept -> Double -> [PlanTree]
buildPlans sp t m p burstPulse =
  let pos = pPos p
      hdg = pHeading p
      tr  = turnRate t

      baseThrust = if burstPulse > 0 then 1.15 else 0.22
      night = isNight (pDaylight p)
      nightBoost = if night then 1.3 else 1.0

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
                             then (0.0, 0.0) -- притаена в водораслите
                             else (turnToward hdg tr pos sh, 1.05)
              next = [ActionStep Flee (fst (fleeTurn hdg tr pos th)) 1.2 10.0 :< []]
          in [ActionStep Hide ht hth safety :< next]
        _ -> []

      -- Хищникът ловува само когато е наистина гладен
      huntPlan = case (sp == Predator, pPrey p) of
        (True, Just pr) | mHunger m > predatorHungerThreshold (pDaylight p) ->
          let d = dist pos pr
              drive = (mHunger m * 42.0 - d * 0.45) * nightBoost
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
              -- близо до храната рибата забавя, за да не кръжи около нея
              fth = if d < 6 then 0.5 else max 0.45 burstPulse
          in [ActionStep Feed ft fth drive :< []]
        _ -> []

      restPlan =
        let tired = if (mMood m == Rest && mEnergy m < 0.72) || mEnergy m < 0.14
                    then (1.0 - mEnergy m) * 40.0
                    else 0.0
            -- Нощем рибите (без хищника) спят, освен ако не ги гони глад или опасност
            sleepy = if night && sp /= Predator then 22.0 else 0.0
            need = max tired sleepy
        in if need > 0 then [ActionStep Rest 0.0 0.0 need :< []] else []

      -- Ято: комбинация от отдалечаване (separation), подравняване (alignment) и привличане (cohesion)
      flockTurn =
        let sep = pFlockSep p
            sepTurn = if len sep > 0.2
                        then 0.75 * turnToward hdg tr pos (pos ^+^ (5.0 *^ sep))
                        else 0.0
            alignTurn = case pFlockHead p of
                          Nothing -> 0.0
                          Just avgH -> 0.45 * clampTo (-1) 1 (normAngle (avgH - hdg) / 0.8)
            cohTurn = case pFlockCo p of
                        Nothing -> 0.0
                        Just co -> 0.35 * turnToward hdg tr pos co
        in clampTo (-1) 1 (sepTurn + alignTurn + cohTurn)

      wanderMood = if mSocial m > 0 && maybe False (const True) (pFlockCo p) then Social else Wander
      goalTurn = turnToward hdg tr pos (mGoal m)
      combinedTurn = clampTo (-1) 1 (0.55 * goalTurn + 0.45 * flockTurn)
      wThrust = if wanderMood == Social then baseThrust * 0.85 else baseThrust
      basePlan = [ActionStep wanderMood combinedTurn wThrust 8.0 :< []]

  in fleePlan ++ hidePlan ++ huntPlan ++ feedPlan ++ restPlan ++ basePlan

brainM :: Species -> Traits -> Mem -> BrainM RandM
brainM sp t m = BrainM $ \p -> do
  let dt = pDt p
      speed = len (pVel p)
      resting = mMood m == Rest
      hasFlock = maybe False (const True) (pFlockCo p)

      hunger
        | pAte p    = max 0 (mHunger m - 0.50)
        | otherwise = min 1 (mHunger m + hungerRate t * dt)

      energy
        | resting   = min 1 (mEnergy m + 0.18 * dt)
        | otherwise = max 0 (mEnergy m - metabolicCost t * dt * (0.35 + speed / maxSpeed t))

  (goal, timer) <-
    if dist (pPos p) (mGoal m) < 3.5 || mTimer m <= 0
      then do
        gx <- randRange 7 (tankW - 7)
        gy <- randRange 4 (tankH - 6)
        tm <- randRange 3.0 9.0
        pure (V gx gy, tm)
      else pure (mGoal m, mTimer m - dt)

  -- Burst-and-glide: периодичен импулс на тяга, последван от плъзгане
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

      -- Стряскане: внезапна заплаха наблизо (само при нова заплаха и след пауза)
      startle = case pThreat p of
        Just th -> mMood m /= Flee && mCool m <= 0 && dist (pPos p) th < 0.55 * fearRadius t
        Nothing -> False
      cool' = if startle then 2.5 else max 0 (mCool m - dt)

      mem1 = m { mHunger = hunger, mEnergy = energy, mGoal = goal
               , mTimer = timer, mBurstTimer = burstTimer', mSocial = max 0 socialT }
      plans = buildPlans sp t mem1 p burstPulse
      chosen = bestPlan (maximumBy (comparing (asScore . bestPlan)) plans)
      mood = asMood chosen
      turn = wallBlend (turnRate t) (pPos p) (pHeading p) (asTurn chosen)
      decision = Decision turn (asThrust chosen) mood hunger energy startle
      mem2 = mem1 { mMood = mood, mCool = cool' }

  pure (decision, brainM sp t mem2)
