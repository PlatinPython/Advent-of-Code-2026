import Control.Monad (join, liftM2)
import Criterion.Main (bench, defaultMain, nfIO)
import Data.List (group, sort, sortOn, uncons)
import Data.Maybe (catMaybes)
import Data.Ord (Down (Down))

main :: IO ()
main =
  defaultMain
    [ bench "Day 01 Part 1" $ nfIO $ part1 "day01/input.txt",
      bench "Day 01 Part 2" $ nfIO $ part2 "day01/input.txt"
    ]

part1 :: String -> IO Int
part1 file = foldl (*) 1 . take 3 . catMaybes . map (fmap fst . uncons) . sortOn (Down . length) . group . sort . map read . lines <$> readFile file

part2 :: String -> IO Int
part2 file = foldl (*) 1 . take 3 . catMaybes . map (fmap fst . uncons) . sortOn length . group . sort . map read . lines <$> readFile file
