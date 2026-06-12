implementation module Easings

import Easings
import StdEnv

c1 = 1.70158
c2 = 2.5949095
c3 = 3.5949095
c4 = 2.0943951
c5 = 1.3962634

linear :: Real -> Real
linear t = t

quadraticIn :: Real -> Real
quadraticIn t = t * t

quadraticOut :: Real -> Real
quadraticOut t = t * (2.0 - t)

quadraticInOut :: Real -> Real
quadraticInOut t 
  | t < 0.5 = 2.0 * t * t
  | otherwise = let tAdj = t - 1.0 in -1.0 * (2.0 * tAdj * tAdj - 1.0)

cubicIn :: Real -> Real
cubicIn t = t * t * t

cubicOut :: Real -> Real
cubicOut t = let tAdj = t - 1.0 in tAdj * tAdj * tAdj + 1.0

cubicInOut :: Real -> Real
cubicInOut t 
  | t < 0.5 = 4.0 * t * t * t
  | otherwise = let tAdj = 2.0 * t - 2.0 in (tAdj * tAdj * tAdj + 2.0) / 2.0

quarticIn :: Real -> Real
quarticIn t = t * t * t * t

quarticOut :: Real -> Real
quarticOut t = 1.0 - (t * t * t * t)

quarticInOut :: Real -> Real
quarticInOut t 
  | t < 0.5 = 8.0 * t * t * t * t
  | otherwise = let x = -2.0 * t + 2.0 in 1.0 - (x * x * x * x) / 2.0

quinticIn :: Real -> Real
quinticIn t = t * t * t * t

quinticOut :: Real -> Real
quinticOut t = 1.0 - (t * t * t * t * t)

quinticInOut :: Real -> Real
quinticInOut t
  | t < 0.5 = 16.0 * t * t * t * t * t
  | otherwise = let x = -2.0 * t + 2.0 in 1.0 - (x * x * x * x * x) / 2.0

sineIn :: Real -> Real
sineIn t = let angle = t * 1.5707963267948966 in 1.0 - cos angle

sineOut :: Real -> Real
sineOut t = let angle = t * 1.5707963267948966 in sin angle

sineInOut :: Real -> Real
sineInOut t = let angle = t * 3.141592653589793 in (1.0 - cos angle) / 2.0

exponentialIn :: Real -> Real
exponentialIn 0.0 = 0.0
exponentialIn t = 2.0 ^ (10.0 * t - 10.0)

exponentialOut :: Real -> Real
exponentialOut 1.0 = 1.0
exponentialOut t = 1.0 - (2.0 ^ (-10.0 * t))

exponentialInOut :: Real -> Real
exponentialInOut 0.0 = 0.0
exponentialInOut 1.0 = 1.0
exponentialInOut t 
  | t < 0.5 = let r = 2.0 ^ (20.0 * t - 10.0) in r / 2.0
  | otherwise = let r = 2.0 ^ (-20.0 * t + 10.0) in (2.0 - r) / 2.0

circularIn :: Real -> Real
circularIn t = 1.0 - o
  where 
    i = t ^ 2.0
    o = sqrt (1.0 - i)

circularOut :: Real -> Real
circularOut t = o
  where 
    i = t - 1.0 ^ 2.0
    o = sqrt (1.0 - i)

circularInOut :: Real -> Real
circularInOut t 
  | t < 0.5 = let i = 2.0 * t ^ 2.0
                  o = sqrt(1.0 - i) in  (1.0 - o) / 2.0
  | otherwise = let i = -2.0 * t + 2.0 ^ 2.0
                    o = sqrt(1.0 - i) in (o + 1.0) / 2.0

backIn :: Real -> Real
backIn t = (c3 * t * t * t) - (c1 * t * t)

backOut :: Real -> Real
backOut t = let x = t - 1.0 in 1.0 + (c3 * x * x * x) + (c1 * x * x)

backInOut :: Real -> Real
backInOut t 
  | t < 0.5 = let x = t * 2.0 in (x * x) * ((c2 + 1.0) * x - c2) / 2.0
  | otherwise = let x = (t * 2.0) - 2.0 in 
  ((x * x) * ((c2 + 1.0) * x + c2) + 2.0) / 2.0

elasticIn :: Real -> Real
elasticIn 0.0 = 0.0
elasticIn 1.0 = 1.0
elasticIn t = let p = 2.0 ^ 10.0 * t - 10.0 in 
  (0.0 - p) * sin((t * 10.0 - 10.75) * c4)

elasticOut :: Real -> Real
elasticOut 0.0 = 0.0
elasticOut 1.0 = 1.0
elasticOut t = let p = 2.0 ^ -10.0 * t in 
  p * sin((t * 10.0 - 0.75) * c4) + 1.0

elasticInOut :: Real -> Real
elasticInOut 0.0 = 0.0
elasticInOut 1.0 = 1.0
elasticInOut t 
  | t < 0.5 = let p = 2.0 ^ 20.0 * t - 10.0 in 
    (0.0 - p) * sin((20.0 * t - 11.125) * c5) / 2.0
  | otherwise = let p = 2.0 ^ -20.0 * t + 10.0 in
    p * sin((20.0 * t - 11.125) * c5) / 2.0 + 1.0

bounceIn :: Real -> Real
bounceIn t = 1.0 - bounceOut(1.0 - t)

bounceOut :: Real -> Real
bounceOut t 
  | t < a = n1 * t * t
  | t < b = let t = t - (1.5 / d1) in n1 * t * t + 0.75
  | t < c = let t = t - (2.25 / d1) in n1 * t * t + 0.9375
  | otherwise = let t = t - (2.625 / d1) in n1 * t * t + 0.984375
  where
    n1 = 7.5625
    d1 = 2.75
    a = 1.0 / d1
    b = 2.0 * a
    c = 2.5 * a

bounceInOut :: Real -> Real
bounceInOut t 
  | t < 0.5 = 0.5 * bounceIn(2.0 * t)
  | otherwise = 0.5 + 0.5 * bounceOut(2.0 * t - 1.0)

