import Control.Monad (replicateM)
import Criterion.Main (bench, defaultMain, nfIO)
import Data.Either (fromRight)
import Data.Function ((&))
import Data.IntSet (elems, singleton)
import Data.IntSet qualified as S (filter, map)
import Data.List (nub)
import Text.Parsec (between, char, digit, parse, sepEndBy1, space, string, try, (<|>))
import Text.Parsec.String (Parser)
import Text.ParserCombinators.Parsec.Number (int)

main :: IO ()
main =
  defaultMain
    [ bench "Day 05 Part 1" $ nfIO $ part1 "day05/input.txt",
      bench "Day 05 Part 2" $ nfIO $ part2 "day05/input.txt"
    ]

type Button = Int -> Int

part1 :: String -> IO Int
part1 file = sum . nub . map ((0 &) . foldl (flip (.)) id) . permutations 3 . fromRight [] . parse parseMicrowave file <$> readFile file
  where
    permutations :: Int -> [a] -> [[a]]
    permutations k xs = concatMap (flip replicateM xs) [0 .. k]

part2 :: String -> IO Int
part2 file = do
  buttons <- fromRight [] . parse parseMicrowave file <$> readFile file
  return . sum . elems . converge (\set -> S.filter (< 10000) . mconcat . map (flip S.map set) $ buttons) . singleton $ 0
  where
    converge :: (Eq a) => (a -> a) -> a -> a
    converge = until =<< ((==) =<<)

parseMicrowave :: Parser [Button]
parseMicrowave = sepEndBy1 parseButton space

parseButton :: Parser Button
parseButton = foldl1 (<|>) . map (try . between (char '[') (char ']')) $ [parseApp, parseMul, parseDiv, parseSwp, parseOct, parseBksp]

parseApp :: Parser Button
parseApp = do
  i <- int
  return (\x -> x * 10 + i)

parseMul :: Parser Button
parseMul = do
  char '*'
  i <- int
  return (* i)

parseDiv :: Parser Button
parseDiv = do
  char '/'
  i <- int
  return (`div` i)

parseSwp :: Parser Button
parseSwp = do
  a <- digit
  string "->"
  b <- digit
  return (read . map (\c -> if c == a then b else c) . show)

parseOct :: Parser Button
parseOct = do
  string "oct"
  return (read . decToOct)
  where
    decToOct :: Int -> String
    decToOct 0 = "0"
    decToOct x = decToOct (x `div` 8) ++ show (x `mod` 8)

parseBksp :: Parser Button
parseBksp = do
  string "bksp"
  return (`div` 10)
