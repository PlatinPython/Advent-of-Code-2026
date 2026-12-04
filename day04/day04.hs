import Criterion.Main (bench, defaultMain, nfIO)
import Data.Foldable (find)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)

main :: IO ()
main =
  defaultMain
    [ bench "Day 04 Part 1" $ nfIO $ part1 "day04/input.txt",
      bench "Day 04 Part 2" $ nfIO $ part2 "day04/input.txt"
    ]

part1 :: String -> IO Int
part1 file = sum . catMaybes . map findSeq . lines <$> readFile file

part2 :: String -> IO Int
part2 file = fromMaybe (-1) . findSeq . concat . lines <$> readFile file

findSeq :: String -> Maybe Int
findSeq seq = do
  p <- find valid [1 .. length seq]
  return . length $ [listToMaybe [c | (i, c) <- zip [0 ..] seq, i `mod` p == r] | r <- [0 .. p - 1]]
  where
    valid p = and [compatible (seq !! i) (seq !! j) | i <- [0 .. length seq - 1], j <- [i + 1 .. length seq - 1], i `mod` p == j `mod` p]
    compatible '?' '?' = True
    compatible '?' _ = True
    compatible _ '?' = True
    compatible a b = a == b
