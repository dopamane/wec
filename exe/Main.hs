module Main (main) where

import Control.Monad
import Data.Binary.Get
import Data.Binary.Put
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as BS
import Data.Rap
import Data.Version
import Data.Wav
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
  <$> option auto (short 't' <> metavar "DBL" <> value 1.5 <> showDefault <> help "delay seconds")
  <*> option auto (short 'p' <> metavar "DBL" <> value 75 <> showDefault <> help "decay percent")
  <*> option auto (short 'c' <> metavar "INT" <> value 2 <> showDefault <> help "count")
  <*> optional (strOption $ short 'i' <> metavar "FILE" <> completer (bashCompleter "file")
      <> help "wav file otherwise STDIN")
  <*> optional (strOption $ short 'o' <> metavar "FILE" <> completer (bashCompleter "file")
      <> help "wav file otherwise STDOUT")

wec :: Double -> Double -> Int -> ByteString -> Either String ByteString
wec t p c i
  | t < 0 = Left $ "delay seconds must be non-negative: " ++ show t
  | p < 0 || p > 100 = Left $ "decay percent out of range: " ++ show p
  | c < 0 = Left $ "echo count must be non-negative: " ++ show c
  | otherwise = do
    w <- case runGetOrFail getRap i of
      Left  (_, _, e) -> Left $ "wec: getRap: " ++ e
      Right (_, _, r) -> toWav r
    case w of
      Wav [fmt@(PCM _ sr _), Aud io] ->
        let n = round $ fromIntegral sr * t
            n' = length io + n * c
            io' = echo n c (1 - p / 100) io
        in fmap runPut $ putRap <=< toRap $ Wav [fmt, Aud $ take n' io']
      _ -> Left "wec: malformed wav file"
