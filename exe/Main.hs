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
  (sr, oM) <- customExecParser (prefs $ showHelpOnError <> showHelpOnEmpty) $
    info (parser <**> simpleVersioner (showVersion version) <**> helper)
    (progDesc "drum n bass synth")
  when (sr<= 0) $ fail $ "sample rate not positive: " ++ show sr
  let sound = kick (fromIntegral sr)
      wav = Wav [PCM 1 sr 16, Aud $ take 44100 sound]
  bs <- either fail (return . runPut) $ putRap =<< toRap wav
  maybe BS.putStr BS.writeFile oM bs

parser :: Parser (Word32, Maybe FilePath)
parser = (,)
  <$> option auto (short 's' <> long "samp" <> metavar "INT" <> value 44100
    <> showDefault <> help "sample rate")
  <*> optional (strOption $ short 'o' <> metavar "FILE" <> completer (bashCompleter "file")
    <> help "wav file otherwise STDOUT")
