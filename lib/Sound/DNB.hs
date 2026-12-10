module Sound.DNB (kick) where

import Data.List

kick
  :: Double -- ^ sample rate
  -> [Double]
kick sr = zipWith (*) (kickAmps sr) (kickPitch sr)

kickAmps :: Double -> [Double]
kickAmps sr = attack ++ sustain ++ release
  where
    attack = take (round $ sr*0.01) $ iterate (+ (1/(0.01*sr))) 0
    sustain = replicate (round $ sr * 0.490) 1
    release = take (round $ sr * 0.05) $ iterate (subtract (1/(0.05*sr))) 1

kickPitch :: Double -> [Double]
kickPitch sr = sin . ((2*pi)*) <$> scanl' acc 0 fs
  where
    acc phi fn = wrap $ phi + fn / sr
    fs = take (round $ sr*0.150) (iterate (subtract (150/(sr*0.150))) 200) ++ repeat 50

wrap :: Double -> Double
wrap d
  | d >= 1 = d - 1
  | otherwise = d
