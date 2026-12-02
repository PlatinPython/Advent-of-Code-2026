import Criterion.Main (bench, defaultMain, nfIO)
import Data.List (sortOn)

main :: IO ()
main =
  defaultMain
    [ bench "Day 02 Part 1" $ nfIO $ part1 "day02/input.txt",
      bench "Day 02 Part 2" $ nfIO $ part2 "day02/input.txt"
    ]

part1 :: String -> IO Int
part1 file = maxDist . takeWhile (/= '\n') <$> readFile file

part2 :: String -> IO Int
part2 file = maxDist . sortOn rank . takeWhile (/= '\n') <$> readFile file
  where
    rank :: Char -> Int
    rank i = maybe maxBound id (lookup i (zip "rvbgyo" [0 ..]))

maxDist :: String -> Int
maxDist ins = fst . foldl (\(s, p) i -> (s + dist p i, i)) (0, 'r') $ ins
  where
    dist :: Char -> Char -> Int
    dist p i = (+ 1) . length . takeWhile (/= i) . drop 1 . dropWhile (/= p) . cycle $ "roygbv"
