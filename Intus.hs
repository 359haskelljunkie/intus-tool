{- Intus - extract hidden text from intus.png
   Usage: runghc Intus.hs intus.png
   Needs JuicyPixels: cabal install --lib JuicyPixels  (or stack runghc --package JuicyPixels)
-}
import Codec.Picture (readImage, convertRGB8, imageData)
import Data.Bits ((.&.))
import Data.Char (chr)
import Data.List (isPrefixOf)
import qualified Data.Vector.Storable as V
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  args <- getArgs
  path <- case args of
    (p:_) -> pure p
    []    -> pure "intus.png"
  result <- readImage path
  img <- case result of
    Left err -> die err
    Right dyn -> pure (convertRGB8 dyn)
  let bytes = bitsToBytes (map (.&. 1) (V.toList (imageData img)))
      text  = decodeUtf8 bytes
  putStr (extract text)

bitsToBytes :: [Int] -> [Int]
bitsToBytes bits = go bits
  where
    go (a:b:c:d:e:f:g:h:rest) =
      (a*128 + b*64 + c*32 + d*16 + e*8 + f*4 + g*2 + h) : go rest
    go _ = []

-- Minimal UTF-8 decoder (enough for the embedded table)
decodeUtf8 :: [Int] -> String
decodeUtf8 [] = []
decodeUtf8 (b:bs)
  | b < 128   = chr b : decodeUtf8 bs
  | b < 224   = case bs of
                  (c:rest) -> chr ((b-192)*64 + (c-128)) : decodeUtf8 rest
                  []       -> []
  | b < 240   = case bs of
                  (c:d:rest) -> chr ((b-224)*4096 + (c-128)*64 + (d-128)) : decodeUtf8 rest
                  _          -> []
  | otherwise = decodeUtf8 bs

extract :: String -> String
extract text
  | "INTUS1\n" `isPrefixOf` text = takeWhileEnd (drop 7 text)
  | otherwise = "Nothing hidden here.\n"
  where
    takeWhileEnd s = case breakOn "---END---" s of
      Just before -> before
      Nothing     -> s

breakOn :: String -> String -> Maybe String
breakOn pat = go ""
  where
    go _ [] = Nothing
    go acc s@(c:cs)
      | pat `isPrefixOf` s = Just (reverse acc)
      | otherwise = go (c:acc) cs
