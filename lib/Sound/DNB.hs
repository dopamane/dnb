module Sound.DNB (kick) where

import Data.List

kick
  :: Double -- ^ sample rate
  -> Double -- ^ amplitude [0,1]
  -> Double -- ^ attack time
  -> Double -- ^ sustain time
  -> Double -- ^ release time
  -> [Double]
kick sr amp atk stn rls = zipWith (*) (repeat amp) $
  zipWith (*) (kickAmps sr atk stn rls) (kickPitch sr)

kickAmps
  :: Double -- ^ samp rate
  -> Double -- ^ attack time
  -> Double -- ^ sustain time
  -> Double -- ^ release time
  -> [Double]
kickAmps sr atk stn rls = attack ++ sustain ++ release
  where
    attack = take (round $ sr*atk) $ iterate' (+ (1/(sr*atk))) 0
    sustain = replicate (round $ sr*stn) 1
    release = take (round $ sr*rls) $ iterate' (subtract (1/(sr*rls))) 1

kickPitch :: Double -> [Double]
kickPitch sr = [sin (2*pi*phase) | phase <- scanl' acc 0 fs]
  where
    acc phi fn = wrap $ phi + fn / sr
    fs = take (round $ sr*0.150) (iterate' (subtract (150/(sr*0.150))) 200) ++ repeat 50

wrap :: Double -> Double
wrap d
  | d >= 1 = d - 1
  | otherwise = d
