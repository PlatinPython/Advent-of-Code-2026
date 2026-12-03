import Control.Monad (guard)
import Criterion.Main (bench, defaultMain, nfIO)
import Data.List (elemIndices, tails)
import Data.Maybe (catMaybes)
import Data.Set (Set, fromList, member)

main :: IO ()
main =
  defaultMain
    [ bench "Day 03 Part 1" $ nfIO $ part1 "day03/input.txt",
      bench "Day 03 Part 2" $ nfIO $ part2 "day03/input.txt"
    ]

type Pos = (Int, Int)

part1 :: String -> IO Int
part1 file = do
  (trees, treeSet) <- parse file
  return . length . filter (\((y, x), d) -> member (y + d, x) treeSet && member (y + d, x + d) treeSet) . map (uncurry dist) . concat . map pairs $ trees
  where
    dist :: Pos -> Pos -> (Pos, Int)
    dist p@(_, x) (_, x') = (p, x' - x)

part2 :: String -> IO Int
part2 file = do
  (trees, treeSet) <- parse file
  return . (flip div 2) . length . filter id . map (all (flip member treeSet)) . catMaybes . map (corners) . pairs . concat $ trees
  where
    corners :: (Pos, Pos) -> Maybe [Pos]
    corners (p1@(y1, x1), p2@(y2, x2)) = do
      let (y3, r) = (y1 + y2 - (x1 - x2)) `divMod` 2
      guard $ r == 0
      let (x3, r) = (x1 + x2 + (y1 - y2)) `divMod` 2
      guard $ r == 0
      let (y4, r) = (y1 + y2 + (x1 - x2)) `divMod` 2
      guard $ r == 0
      let (x4, r) = (x1 + x2 - (y1 - y2)) `divMod` 2
      guard $ r == 0
      Just [p1, p2, (y3, x3), (y4, x4)]

pairs :: [a] -> [(a, a)]
pairs xs = [(x, y) | (x : ys) <- tails xs, y <- ys]

parse :: String -> IO ([[Pos]], Set Pos)
parse file = do
  trees <- filter (not . null) . snd . foldl (\(i, l) x -> (i + 1, l ++ [map (i,) x])) (0, []) . map (elemIndices '#') . lines <$> readFile file
  let treeSet = fromList . concat $ trees
  return (trees, treeSet)
