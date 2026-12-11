import Control.Arrow (first, second)
import Criterion.Main (bench, defaultMain, nfIO)
import Data.List (transpose, uncons)
import Data.List.Split (dropFinalBlank, keepDelimsR, split, splitOn, whenElt)
import Data.Map (Map)
import Data.Map qualified as M (empty, insert, lookup, notMember, singleton, (!))
import Data.Maybe (fromJust, listToMaybe)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq (ViewL (EmptyL, (:<)), singleton, viewl, (|>))
import Data.Set (Set)
import Data.Set qualified as Set (fromList, insert, member, minView, notMember, singleton, toList)

main :: IO ()
main =
  defaultMain
    [ bench "Day 10 Part 1" $ nfIO $ part1 "day10/input.txt",
      bench "Day 10 Part 2" $ nfIO $ part2 "day10/input.txt"
    ]

type Pos = (Int, Int)

data Dir = N | S | E | W deriving (Eq, Ord)

type State = [Pos]

type Maze = Set Pos

type DistMap = Map Pos Int

part1 :: String -> IO Int
part1 = solve solve' sum
  where
    solve' :: (Pos, Pos, Maze) -> Int
    solve' (start, end, maze) = singleMazeDistances maze start M.! end

part2 :: String -> IO Int
part2 = solve id solve'
  where
    solve' :: [(Pos, Pos, Maze)] -> Int
    solve' mazes = do
      let (starts, ends, mazes') = unzip3 mazes
      case aStar mazes' (map (uncurry singleMazeDistances) . zip mazes' $ ends) starts ends of
        Nothing -> 0
        Just path -> length path - 1

solve :: ((Pos, Pos, Maze) -> a) -> ([a] -> Int) -> FilePath -> IO Int
solve single group file = foldl (*) 1 . map (group . map (single . setup . transpose) . (\([x], l) -> map (x :) $ l) . fromJust . uncons . split (dropFinalBlank . keepDelimsR . whenElt $ (all (== '#'))) . transpose . lines) . splitOn "\n\n" <$> readFile file

setup :: [String] -> (Pos, Pos, Maze)
setup maze = do
  let Just start = listToMaybe [(x, y) | y <- [0 .. length maze - 1], x <- [0 .. length (maze !! y) - 1], maze !! y !! x == '@']
  let Just end = listToMaybe [(x, y) | y <- [0 .. length maze - 1], x <- [0 .. length (maze !! y) - 1], maze !! y !! x == 'S']
  let maze' = Set.fromList [(x, y) | y <- [0 .. length maze - 1], x <- [0 .. length (fromJust . listToMaybe $ maze) - 1], maze !! y !! x /= '#']
  (start, end, maze')

singleMazeDistances :: Maze -> Pos -> DistMap
singleMazeDistances open goal
  | (Set.notMember goal open) = M.empty
  | otherwise = search (Seq.singleton goal) (M.singleton goal 0)
  where
    search :: Seq Pos -> DistMap -> DistMap
    search !queue !dist =
      case Seq.viewl queue of
        Seq.EmptyL -> dist
        pos Seq.:< rest ->
          let next = [next | next <- children pos, Set.member next open, M.notMember next dist]
              !dist' = foldr (\next -> M.insert next (dist M.! pos + 1)) dist next
              !queue' = foldl (Seq.|>) rest next
           in search queue' dist'
    children :: Pos -> [Pos]
    children pos = [second (subtract 1), first (+ 1), second (+ 1), first (subtract 1)] <*> [pos]

aStar :: [Maze] -> [DistMap] -> State -> State -> Maybe [State]
aStar mazes distances start goal = search (Set.singleton (heuristic start, 0, start)) (M.singleton start 0) (M.singleton start Nothing)
  where
    heuristic :: State -> Int
    heuristic state = maximum [distances !! i M.! position | (i, position) <- zip [0 ..] state]
    search :: Set (Int, Int, State) -> Map State Int -> Map State (Maybe State) -> Maybe [State]
    search !frontier !costs !parents =
      case Set.minView frontier of
        Nothing -> Nothing
        Just ((_, g, state), remaining)
          | M.lookup state costs /= Just g -> search remaining costs parents
          | state == goal -> Just (reconstruct parents state)
          | otherwise ->
              let !(frontier', costs', parents') = foldl' (relax g state) (remaining, costs, parents) (neighbors mazes state)
               in search frontier' costs' parents'
    relax :: Int -> State -> (Set (Int, Int, State), Map State Int, Map State (Maybe State)) -> State -> (Set (Int, Int, State), Map State Int, Map State (Maybe State))
    relax g from !(frontier, costs, parents) next =
      let !newG = g + 1
       in case M.lookup next costs of
            Just oldG | oldG <= newG -> (frontier, costs, parents)
            _ -> (Set.insert (newG + heuristic next, newG, next) frontier, M.insert next newG costs, M.insert next (Just from) parents)
    reconstruct :: Map State (Maybe State) -> State -> [State]
    reconstruct parents = go []
      where
        go acc state =
          case M.lookup state parents of
            Just Nothing -> state : acc
            Just (Just previous) -> go (state : acc) previous
            Nothing -> acc

neighbors :: [Maze] -> State -> [State]
neighbors mazes state = Set.toList . Set.fromList $ [step mazes move state | move <- [N, E, S, W]]
  where
    step :: [Maze] -> Dir -> State -> State
    step mazes move positions = zipWith moveOne mazes positions
      where
        (dx, dy) = delta move
        moveOne :: Maze -> Pos -> Pos
        moveOne maze (x, y) = let next = (x + dx, y + dy) in if Set.member next maze then next else (x, y)
        delta :: Dir -> Pos
        delta N = (0, 1)
        delta E = (1, 0)
        delta S = (0, -1)
        delta W = (-1, 0)
