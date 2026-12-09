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
