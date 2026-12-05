module Main (main) where

import Control.Monad
import Data.Binary.Get
import Data.Binary.Put
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as BS
import Data.Rap
import Data.Version
import Data.Wav
import Data.Word
import Options.Applicative
import Paths_wec
import Sound.Echo

main :: IO ()
main = do
  (t, p, c, iM, oM) <- customExecParser prefs' $
    info (parser <**> simpleVersioner (showVersion version) <**> helper) $
    progDesc "wav echo effect"
  bs  <- maybe BS.getContents BS.readFile iM
  maybe BS.putStr BS.writeFile oM =<< either fail return (wec t p c bs)

prefs' :: ParserPrefs
prefs' = prefs $ showHelpOnError <> showHelpOnEmpty

parser :: Parser (Double, Double, Int, Maybe FilePath, Maybe FilePath)
parser = (,,,,)
  <$> option auto (short 't' <> metavar "DBL" <> help "delay seconds")
  <*> option auto (short 'p' <> metavar "DBL" <> help "decay percent")
  <*> option auto (short 'c' <> metavar "INT" <> help "count")
  <*> optional (strOption $ short 'i' <> metavar "FILE" <> completer (bashCompleter "file")
      <> help "input wav file otherwise STDIN")
  <*> optional (strOption $ short 'o' <> metavar "FILE" <> completer (bashCompleter "file")
      <> help "output wav file otherwise STDOUT")

wec :: Double -> Double -> Int -> ByteString -> Either String ByteString
wec t p c i
  | t < 0 = Left $ "delay seconds must be non-negative: " ++ show t
  | p < 0 || p > 100 = Left $ "decay percent out of range: " ++ show p
  | c < 0 = Left $ "echo count must be non-negative: " ++ show c
  | otherwise = do
    w <- case runGetOrFail getRap i of
      Left  (_, _, e) -> Left $ "wec: getRap: " ++ e
      Right (_, _, r) -> toWav r
    (fmt, samples) <- case w of
      Wav [Fmt fmt, Aud samples] -> Right (fmt, samples)
      _ -> Left "wec: malformed wav file"
    let n = round $ fromIntegral (sampRate fmt) * t
        n' = length samples + n * c
    when (fromIntegral n' > (maxBound :: Word32)) $
      Left $ "wec: echo sample count too large: " ++ show n'
    let samples' = take n' $ echo n c (1 - p / 100) samples
    r' <- toRap $ Wav [Fmt fmt, Aud samples']
    runPut <$> putRap r'
