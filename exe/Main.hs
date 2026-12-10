module Main (main) where

import Control.Monad
import Data.Binary.Put
import qualified Data.ByteString.Lazy as BS
import Data.Rap
import Data.Version
import Data.Wav
import Data.Word
import Options.Applicative
import Paths_dnb
import Sound.DNB

main :: IO ()
main = do
  (sr, amp, atk, stn, rls, oM) <- customExecParser (prefs $ showHelpOnError <> showHelpOnEmpty) $
    info (parser <**> simpleVersioner (showVersion version) <**> helper)
    (progDesc "drum n bass synth")
  when (sr<= 0) $ fail $ "sample rate not positive: " ++ show sr
  when (amp < 0 || amp > 100) $ fail $ "amplitude percent out of range: " ++ show amp
  let io  = kick (fromIntegral sr) (amp / 100) atk stn rls
      wav = Wav [PCM 1 sr 16, Aud io]
  bs <- either fail (return . runPut) $ putRap =<< toRap wav
  maybe BS.putStr BS.writeFile oM bs

parser :: Parser (Word32, Double, Double, Double, Double, Maybe FilePath)
parser = (,,,,,)
  <$> option auto (short 's' <> long "samp" <> metavar "INT" <> value 44100
    <> showDefault <> help "sample rate")
  <*> option auto (short 'a' <> long "amp" <> metavar "DBL" <> value 80
    <> showDefault <> help "amplitude percent")
  <*> option auto (long "atk" <> metavar "DBL" <> value 0.01 <> showDefault
    <> help "attack time seconds")
  <*> option auto (long "stn" <> metavar "DBL" <> value 0.44 <> showDefault
    <> help "sustain time seconds")
  <*> option auto (long "rls" <> metavar "DBL" <> value 0.05 <> showDefault
    <> help "release time seconds")
  <*> optional (strOption $ short 'o' <> metavar "FILE" <> completer (bashCompleter "file")
    <> help "wav file otherwise STDOUT")
