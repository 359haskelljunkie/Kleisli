module Kleisli.Geometry where

import Kleisli.Types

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

clampTo :: Double -> Double -> Double -> Double
clampTo lo hi = max lo . min hi

-- Нормализира ъгъл в интервала [-pi, pi]
normAngle :: Double -> Double
normAngle a =
  let twoPi = 2 * pi
      x = (a + pi) `mod'` twoPi - pi
  in if x < -pi then x + twoPi else x
  where
    mod' x y = x - fromIntegral (floor (x / y) :: Int) * y

-- Желан завой в [-1, 1] към целева точка. Командата е ДЯЛ от максималната
-- ъглова скорост: пълна при грешка над ~46 градуса (0.8 rad), пропорционална
-- под нея. Реалната скорост на завиване се получава в stepBody (команда * turnRate).
-- Вторият параметър се пази само за съвместимост с извикващия код.
turnToward :: Double -> Double -> V -> V -> Double
turnToward heading _turnRate pos target =
  let d = target ^-^ pos
  in if len d < 1e-6
       then 0
       else
         let desired = atan2 (2 * sndY d) (fstX d)
             diff = normAngle (desired - heading)
         in clampTo (-1) 1 (diff / 0.8)
  where
    fstX (V x _) = x
    sndY (V _ y) = y

-- Чиста функция на тялото: тласъкът дърпа скоростта към thrust * maxSpeed,
-- водата съпротивлява, завоят е команда * turnRate. Течението е скорост
-- (клетки/сек по x, редове/сек по y).
stepBody :: Double -> Double -> Double -> V -> Control -> Body -> Body
stepBody dt maxTurnRate maxV current (Control rawTurn rawThrust startle) b =
  let turnCmd = clampTo (-1) 1 rawTurn
      thrustCmd = clampTo 0 1.45 rawThrust
      effectiveTurnRate = max 0.05 maxTurnRate

      -- Текуща скорост във физични единици (редът е 2x по-висок от колоната)
      V vx0 vy0 = bVel b
      speed0 = sqrt (vx0 * vx0 + 4 * vy0 * vy0)

      -- C-start: мигновен завой встрани и тласък
      (hdgS, speedS)
        | startle   = (normAngle (bHeading b + turnCmd * 1.2), max speed0 (1.5 * maxV))
        | otherwise = (bHeading b, speed0)

      heading0 = normAngle (hdgS + turnCmd * effectiveTurnRate * dt)
      speed' = clampTo 0 (1.7 * maxV) (speedS + dt * 2.2 * (thrustCmd * maxV - speedS))

      V px py = bPos b
      V cx cy = current
      nx = px + dt * (speed' * cos heading0 + cx)
      ny = py + dt * (0.5 * speed' * sin heading0 + cy)

      -- Удар в стена: отскок от страничните, плъзгане по пода и тавана
      hitX = nx < 2 || nx > tankW - 2
      hitY = ny < 2 || ny > swimFloor
      slideH = if cos heading0 >= 0 then 0 else pi
      heading' | hitX && hitY = slideH
               | hitX         = normAngle (pi - heading0)
               | hitY         = slideH
               | otherwise    = heading0
      speedF = if hitX || hitY then 0.7 * speed' else speed'
      pos' = V (clampTo 2 (tankW - 2) nx) (clampTo 2 swimFloor ny)
      vel' = V (speedF * cos heading') (0.5 * speedF * sin heading')

      -- Фазата на опашката расте със скоростта
      phase' = bPhase b + speedF * dt * (1.35 + 1.8 * thrustCmd)

      -- Сегментите следват главата с фиксирана стъпка (твърда верига)
      segSpacing = 0.72
      spine' = followChain pos' segSpacing (bSpine b)
  in Body pos' vel' heading' phase' spine'

followChain :: V -> Double -> [V] -> [V]
followChain _ _ [] = []
followChain leader spacing (seg:rest) =
  let delta = seg ^-^ leader
      d = dist leader seg
      seg' = if d < 1e-6
               then leader ^-^ V spacing 0
               else leader ^+^ ((spacing / d) *^ delta)
  in seg' : followChain seg' spacing rest
