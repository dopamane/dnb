module Sound.DNB (kick) where

import Data.List

kick :: [Double]
kick = zipWith (*) (iterate (* 0.999595) 1) $ sin . ((2*pi)*) <$> scanl' acc 0 fs
  where
    acc phi fn = wrap $ phi + fn / 44100
    fs = take 2000 (iterate (subtract 0.07469) 200) ++ repeat 50

wrap :: Double -> Double
wrap d
  | d > 1 = 0
  | otherwise = d
