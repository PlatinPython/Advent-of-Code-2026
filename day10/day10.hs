import Control.Arrow (first, second)
import Criterion.Main (bench, defaultMain, nfIO)
import Data.Array ((!))
import Data.Graph (Graph, Vertex, graphFromEdges)
import Data.IntMap (IntMap)
import Data.IntMap qualified as IM (insert, notMember, singleton, (!))
import Data.List (transpose, uncons)
import Data.List.Split (dropFinalBlank, keepDelimsR, split, splitOn, whenElt)
import Data.Maybe (fromJust, listToMaybe)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq (ViewL (EmptyL, (:<)), singleton, viewl, (|>))
import Data.Set qualified as Set (fromList, toList)

main :: IO ()
main =
  defaultMain
    [ bench "Day 10 Part 1" $ nfIO $ part1 "day10/input.txt",
      bench "Day 10 Part 2" $ nfIO $ part2 "day10/input.txt"
    ]

type Pos = (Int, Int)

part1 :: String -> IO Int
part1 file = do
  foldl (*) 1 . map (sum . map (solve . transpose) . (\([x], l) -> map (x :) $ l) . fromJust . uncons . split (dropFinalBlank . keepDelimsR . whenElt $ (all (== '#'))) . transpose . lines) . splitOn "\n\n" <$> readFile file
  where
    solve :: [String] -> Int
    solve maze = do
      let (start, end, (graph, _, vertexFromKey)) = setup maze
      let Just start' = vertexFromKey start
      let Just end' = vertexFromKey end
      bfsDistances graph start' IM.! end'

part2 :: String -> IO Int
part2 file = undefined

setup :: [String] -> (Pos, Pos, (Graph, Vertex -> (Pos, Pos, [Pos]), Pos -> Maybe Vertex))
setup maze = do
  let Just start = listToMaybe [(x, y) | y <- [0 .. length maze - 1], x <- [0 .. length (maze !! y) - 1], maze !! y !! x == '@']
  let Just end = listToMaybe [(x, y) | y <- [0 .. length maze - 1], x <- [0 .. length (maze !! y) - 1], maze !! y !! x == 'S']
  (start, end, mazeToGraph maze)

mazeToGraph :: [String] -> (Graph, Vertex -> (Pos, Pos, [Pos]), Pos -> Maybe Vertex)
mazeToGraph maze = graphFromEdges [(cell, cell, children cell) | cell <- Set.toList freeSpace]
  where
    freeSpace = Set.fromList [(x, y) | y <- [0 .. length maze - 1], x <- [0 .. length (fromJust . listToMaybe $ maze) - 1], maze !! y !! x /= '#']
    children :: Pos -> [Pos]
    children pos = [second (subtract 1), first (+ 1), second (+ 1), first (subtract 1)] <*> [pos]

bfsDistances :: Graph -> Vertex -> IntMap Int
bfsDistances graph start = go (Seq.singleton start) (IM.singleton start 0)
  where
    go :: Seq Int -> IntMap Int -> IntMap Int
    go queue dist =
      case Seq.viewl queue of
        Seq.EmptyL -> dist
        v Seq.:< rest ->
          let next = filter (`IM.notMember` dist) (graph ! v)
              dist' = foldr (\w -> IM.insert w (dist IM.! v + 1)) dist next
              queue' = foldl (Seq.|>) rest next
           in go queue' dist'
