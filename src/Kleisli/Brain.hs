module Kleisli.Brain where

import Data.List (maximumBy)
import Data.Ord (comparing)
import Kleisli.Types
import Kleisli.Geometry

-- Species-specific baseline traits and inheritance.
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

bestPlan :: PlanTree -> ActionStep
bestPlan (root :< []) = root
bestPlan (root :< branches) =
  let childBest = maximumBy (comparing asScore) (map bestPlan branches)
  in root { asScore = asScore root + 0.55 * asScore childBest }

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
