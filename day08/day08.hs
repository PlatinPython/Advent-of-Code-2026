import Control.Arrow ((&&&))
import Control.Lens (over, _1, _2)
import Criterion.Main (bench, defaultMain, nfIO)
import Text.Parsec (lower, many, newline, string)
import Text.Parsec.String (Parser, parseFromFile)
import Text.ParserCombinators.Parsec.Number (int)

main :: IO ()
main =
  defaultMain
    [ bench "Day 08 Part 1" $ nfIO $ part1 "day08/input.txt",
      bench "Day 08 Part 2" $ nfIO $ part2 "day08/input.txt"
    ]

part1 :: String -> IO String
part1 = solve 0

part2 :: String -> IO String
part2 = solve 100_000_000_000_000

solve :: Int -> String -> IO String
solve offset file = do
  Right (seed, (start, len)) <- fmap (over (_2 . _1) (+ offset)) <$> parseFromFile parseInput file
  return . map ((seed !!) . mapIndex (length seed)) $ [(start - 1) .. (start + len - 2)]
  where
    mapIndex :: Int -> Int -> Int
    mapIndex len i =
      if i < len
        then
          i
        else do
          let n' = (+ 1) . floor . (/ 2) . (subtract 1) . sqrt . fromIntegral . (+ 1) . (8 *) $ (i - len)
          mapIndex len . ((2 * n') +) . (subtract 2) . negate . (i -) . (len +) . (`div` 2) . uncurry (*) . (id &&& subtract 1) $ n'

parseInput :: Parser (String, (Int, Int))
parseInput = do
  string "Seed: "
  seed <- many lower
  newline
  string "Password start: "
  start <- int
  newline
  string "Password length: "
  len <- int
  return (seed, (start, len))
