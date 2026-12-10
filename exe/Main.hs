module Main (main) where

import Data.Binary.Put
import qualified Data.ByteString.Lazy as BS
import Data.Rap
import Data.Wav
import Sound.DNB

main :: IO ()
main = do
  let wav = Wav [PCM 1 44100 16, Aud $ take 44100 $ kick 44100]
  bs <- either fail return $ fmap runPut $ putRap =<< toRap wav
  BS.putStr bs
