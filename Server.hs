{-# LANGUAGE ScopedTypeVariables #-}
-- Server.hs : TCP сървър (задача 14), чист Haskell + пакета "network"
-- Компилация: ghc -O2 Server.hs -o server      (cabal install --lib network)
-- Слуша на 127.0.0.1:3301, а Tor hidden service го публикува.
module Main (main) where

import           Control.Concurrent       (forkIO)
import           Control.Exception        (SomeException, finally, try)
import           Control.Monad            (forever, void)
import qualified Data.ByteString          as B
import           Data.Char                (toUpper)
import           Data.List                (foldl', unfoldr)
import           Network.Socket
import           System.IO

-- ---------------------------------------------------------------- случайност

-- Криптографски случайни байтове от ОС
randBytes :: Int -> IO B.ByteString
randBytes n = withBinaryFile "/dev/urandom" ReadMode (\f -> B.hGet f n)

-- Случайно Integer в [0, m)
randBelow :: Integer -> IO Integer
randBelow m = do
  let len = length (unfoldr (\x -> if x == 0 then Nothing else Just (x, x `div` 256)) m) + 8
  bs <- randBytes len
  return (foldl' (\a b -> a * 256 + fromIntegral b) 0 (B.unpack bs) `mod` m)

-- ---------------------------------------------------------------- математика

modPow :: Integer -> Integer -> Integer -> Integer
modPow _ 0 m = 1 `mod` m
modPow b e m
  | even e    = let h = modPow b (e `div` 2) m in h * h `mod` m
  | otherwise = b * modPow b (e - 1) m `mod` m

-- Миллер-Рабин (детерминиран за n < 3.3*10^24 с тези основи)
isPrime :: Integer -> Bool
isPrime n
  | n < 2 = False
  | n `elem` smalls = True
  | any (\p -> n `mod` p == 0) smalls = False
  | otherwise = all witness smalls
  where
    smalls = [2,3,5,7,11,13,17,19,23,29,31,37]
    (s, d) = decompose (n - 1) 0
    decompose x k | even x = decompose (x `div` 2) (k + 1)
                  | otherwise = (k :: Int, x)
    witness a =
      let x = modPow a d n
      in x == 1 || x == n - 1 || any (== n - 1) (take (s - 1) (tail (iterate (\y -> y * y `mod` n) x)))

-- Основа 29 : 0-9 и A-S  (3301 -> 3QO)
base29 :: Integer -> String
base29 0 = "0"
base29 n = reverse (go n)
  where
    alphabet = ['0'..'9'] ++ ['A'..'S']
    go 0 = []
    go x = alphabet !! fromIntegral (x `mod` 29) : go (x `div` 29)

-- ---------------------------------------------------------------- QUINE и KOAN

-- Програма на Haskell, която печата собствения си код (без четене на файл)
quineSrc :: String
quineSrc = q ++ show q
  where q = "main = putStrLn $ q ++ show q where q = "

koans :: [String]
koans =
  [ "A monk asked Joshu: Has a dog Buddha-nature? Joshu said: Mu."
  , "Before enlightenment: chop wood, carry water. After enlightenment: chop wood, carry water."
  , "If you meet the Buddha on the road, kill him."
  , "What is the sound of one hand clapping?"
  , "Two monks argued about a flag. One said the flag moves, the other said the wind moves. Huineng said: Your mind moves."
  , "Empty your cup so that it may be filled."
  ]

-- ---------------------------------------------------------------- протокол

sendLine :: Handle -> String -> IO ()
sendLine h s = hPutStr h (s ++ "\r\n") >> hFlush h

reply :: Handle -> Int -> String -> String -> IO ()
reply h code name msg =
  sendLine h (pad code ++ " " ++ name ++ (if null msg then "" else " " ++ msg))
  where pad c = let s = show c in replicate (2 - length s) '0' ++ s

recvLine :: Handle -> IO (Maybe String)
recvLine h = do
  r <- try (hGetLine h)
  case r of
    Left (_ :: SomeException) -> return Nothing
    Right l -> return (Just (filter (/= '\r') l))

readAllUntilDot :: Handle -> IO [String]
readAllUntilDot h = do
  ml <- recvLine h
  case ml of
    Nothing  -> return []
    Just "." -> return []
    Just l   -> (l :) <$> readAllUntilDot h

readInteger :: String -> Maybe Integer
readInteger s = case reads s of
  [(n, "")] -> Just n
  _         -> Nothing

session :: Handle -> IO ()
session h = do
  reply h 0 "WELCOME" "Hello, traveller"
  loop
  where
    err = reply h 2 "ERROR"
    loop = do
      ml <- recvLine h
      case ml of
        Nothing -> return ()
        Just line -> case words line of
          []            -> err "Empty command" >> loop
          (cmd : args)  -> dispatch (map toUpper cmd) args

    dispatch "GOODBYE" _ = reply h 99 "GOODBYE" "Bye"

    dispatch "RAND" [a] = do
      case readInteger a of
        Just n | n >= 0 && n <= 65536 -> do
          bs <- randBytes (fromIntegral n)
          reply h 3 "DATA" (show n ++ " random numbers follow")
          mapM_ (sendLine h . show) (B.unpack bs)
          sendLine h "."
        _ -> err "RAND needs n in 0..65536"
      loop

    dispatch "BASE29" [a] = do
      case readInteger a of
        Just n | n >= 0 -> reply h 3 "DATA" (base29 n)
        _               -> err "BASE29 needs a non-negative integer"
      loop

    dispatch "QUINE" _ = do
      reply h 3 "DATA" "Haskell quine follows"
      sendLine h quineSrc
      sendLine h "."
      loop

    dispatch "CODE" _ = do
      r <- try (readFile "Server.hs")
      case r of
        Left (_ :: SomeException) -> err "Source not available"
        Right src -> do
          reply h 3 "DATA" "Source code follows"
          mapM_ (sendLine h) (lines src)
          sendLine h "."
      loop

    dispatch "KOAN" _ = do
      i <- randBelow (fromIntegral (length koans))
      reply h 3 "DATA" (koans !! fromIntegral i)
      loop

    dispatch "DH" [a] = do
      case readInteger a of
        Just p | p > 3 && isPrime p -> dh p
        _                           -> err "DH needs a prime modulus > 3"
      loop

    dispatch "NEXT" _ = do
      reply h 1 "OK" "Send next instructions, end with ."
      ls <- readAllUntilDot h
      appendFile "next.txt" (unlines ls)
      reply h 1 "OK" "Stored"
      loop

    dispatch _ _ = err "Unknown command or bad arguments" >> loop

    dh p = do
      g <- (+ 2) <$> randBelow (p - 3)      -- основа в [2, p-2]
      a <- (+ 2) <$> randBelow (p - 3)      -- таен показател
      let pub = modPow g a p
      reply h 3 "DATA" ("g=" ++ show g ++ " A=" ++ show pub)
      ml <- recvLine h
      case ml >>= readInteger of
        Just b | b > 1 && b < p -> reply h 3 "DATA" (show (modPow b a p))
        _                       -> err "Invalid client value"

-- ---------------------------------------------------------------- main

main :: IO ()
main = withSocketsDo $ do
  addr : _ <- getAddrInfo (Just defaultHints { addrFlags = [AI_PASSIVE], addrSocketType = Stream })
                          (Just "127.0.0.1") (Just "3301")
  sock <- socket (addrFamily addr) Stream defaultProtocol
  setSocketOption sock ReuseAddr 1
  bind sock (addrAddress addr)
  listen sock 32
  putStrLn "Listening on 127.0.0.1:3301"
  forever $ do
    (conn, _) <- accept sock
    h <- socketToHandle conn ReadWriteMode
    hSetBuffering h LineBuffering
    hSetNewlineMode h noNewlineTranslation
    void $ forkIO (session h `finally` hClose h)
