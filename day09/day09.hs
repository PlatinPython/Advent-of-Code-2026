import Control.Arrow (first, (&&&), (***))
import Control.Monad (filterM)
import Criterion.Main (bench, defaultMain, nfIO)
import Data.Array.IO (IOArray, getAssocs, getBounds, getElems, inRange, modifyArray, newListArray, readArray, writeArray)
import Data.List (find, transpose)
import Data.Maybe (fromJust, fromMaybe, isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set (elems, empty, fromList, member)

main :: IO ()
main =
  defaultMain
    [ bench "Day 09 Part 1" $ nfIO $ part1 "day09/input.txt",
      bench "Day 09 Part 2" $ nfIO $ part2 "day09/input.txt"
    ]

type Pos = (Int, Int)

data Dir = N | E | S | W deriving (Eq, Ord, Show)

data Tile = Wall | Empty | Conn (Set Dir) deriving (Eq, Show)

type Bounds = (Pos, Pos)

type Mainboard = IOArray Pos Tile

part1 :: String -> IO Int
part1 file = do
  input <- map (map parseTile) . lines <$> readFile file
  let (Just xSize, ySize) = (length <$> listToMaybe input, length input)
  mainboard <- placeForcedTiles =<< newListArray ((0, 0), (xSize - 1, ySize - 1)) (concat . transpose $ input)
  getBoardPrintTime mainboard

part2 :: String -> IO Int
part2 file = do
  input <- map (map parseTile) . lines <$> readFile file
  let (Just xSize, ySize) = (length <$> listToMaybe input, length input)
  mainboard <- placeForcedTiles =<< newListArray ((0, 0), (xSize - 1, ySize - 1)) (concat . transpose $ input)
  total <- length . filter (/= Wall) <$> getElems mainboard
  walk mainboard (0, 0) total
  getBoardPrintTime mainboard
  where
    walk :: Mainboard -> Pos -> Int -> IO Bool
    walk mainboard p total = do
      tiles <- fmap fst . dropWhile ((/= Empty) . snd) . dropWhile ((< p) . fst) <$> getAssocs mainboard
      case tiles of
        (c : n : _) -> do
          neighbors <- fmap (zip [N, E, S, W]) . mapM (fmap (fromMaybe Wall) . (mainboard !?) . snd . applyDir) . liftA2 (,) [N, E, S, W] $ [c]
          let options = getTraceOptions $ neighbors
          go options c n
        otherwise -> fmap ((Just total) ==) . (\p -> loopLength mainboard p total) =<< fst . fromJust . find ((/= Wall) . snd) <$> getAssocs mainboard
      where
        findM :: (a -> IO Bool) -> [a] -> IO (Maybe a)
        findM _ [] = return Nothing
        findM p (x : xs) = do
          q <- p x
          if q then return (Just x) else findM p xs
        go :: [Tile] -> Pos -> Pos -> IO Bool
        go [] p n = do
          writeArray mainboard p Empty
          return False
        go (t : ts) p n = do
          writeArray mainboard p t
          closedEarly <- fromMaybe False . fmap (< total) <$> loopLength mainboard p total
          if not closedEarly
            then do
              b <- walk mainboard n total
              if b
                then
                  return True
                else go ts p n
            else
              go ts p n
    loopLength :: Mainboard -> Pos -> Int -> IO (Maybe Int)
    loopLength mainboard start total = go Nothing start 0
      where
        go :: Maybe Dir -> Pos -> Int -> IO (Maybe Int)
        go _ _ i | i > total = return Nothing
        go d current i = do
          tile <- mainboard !? current
          if (== Empty) . fromJust $ tile
            then
              return Nothing
            else case first (Just . opposite) . applyDir . (,current) <$> find (uncurry (&&) . (canConnect (fromJust tile) &&& testDir d)) [N, E, S, W] of
              Just (d', p) ->
                if p == start
                  then do
                    return $ Just (i + 1)
                  else
                    go d' p (i + 1)
              Nothing -> return Nothing
          where
            testDir :: Maybe Dir -> Dir -> Bool
            testDir Nothing _ = True
            testDir (Just d) d' = d /= d'
            canConnect :: Tile -> Dir -> Bool
            canConnect Empty _ = True
            canConnect Wall _ = False
            canConnect (Conn dirs) d = d `Set.member` dirs

(!?) :: Mainboard -> Pos -> IO (Maybe Tile)
mainboard !? pos = do
  bounds <- getBounds mainboard
  if inRange bounds pos
    then
      Just <$> readArray mainboard pos
    else return Nothing

placeForcedTiles :: Mainboard -> IO Mainboard
placeForcedTiles = fmap snd . untilM (not . fst) updateMainboard . (True,)
  where
    getDeductions :: Mainboard -> IO [(Pos, Maybe Tile)]
    getDeductions mainboard = do
      poss <- filterM (fmap (== Empty) . readArray mainboard) =<< fmap fst <$> getAssocs mainboard
      fmap (zip poss) . mapM (fmap getTrace . mapM getTile . fmap applyDir . liftA2 (,) [N, E, S, W] . (: [])) $ poss
      where
        getTile :: (Dir, Pos) -> IO (Dir, Tile)
        getTile (d, p) = (d,) <$> fromMaybe Wall <$> mainboard !? p
        getTrace :: [(Dir, Tile)] -> Maybe Tile
        getTrace neighbors = do
          let options = getTraceOptions neighbors
          if (== 1) . length $ options
            then
              listToMaybe options
            else
              Nothing
    applyDeductions :: Tile -> Maybe Tile -> Tile
    applyDeductions e Nothing = e
    applyDeductions Empty (Just d) = d
    updateMainboard :: (Bool, Mainboard) -> IO (Bool, Mainboard)
    updateMainboard (_, mainboard) = do
      deductions <- getDeductions mainboard
      mapM_ (\(p, e) -> modifyArray mainboard p (flip applyDeductions e)) deductions
      return ((/= 0) . length . filter (isJust . snd) $ deductions, mainboard)
    untilM :: (a -> Bool) -> (a -> IO a) -> a -> IO a
    untilM cond f a
      | cond a = return a
      | otherwise = f a >>= untilM cond f

applyDir :: (Dir, Pos) -> (Dir, Pos)
applyDir (N, (x, y)) = (N, (x, y - 1))
applyDir (E, (x, y)) = (E, (x + 1, y))
applyDir (S, (x, y)) = (S, (x, y + 1))
applyDir (W, (x, y)) = (W, (x - 1, y))

getTraceOptions :: [(Dir, Tile)] -> [Tile]
getTraceOptions neighbors = filter (\c -> all (\(d, n) -> compatible d c n) neighbors) allTiles
  where
    allTiles :: [Tile]
    allTiles = map parseTile "|-F7LJ"

opposite :: Dir -> Dir
opposite N = S
opposite E = W
opposite S = N
opposite W = E

compatible :: Dir -> Tile -> Tile -> Bool
compatible _ Empty _ = True
compatible _ _ Empty = True
compatible d a b = (Set.member d $ connections a) == (Set.member (opposite d) $ connections b)
  where
    connections :: Tile -> Set Dir
    connections Wall = Set.empty
    connections Empty = Set.fromList [N, E, S, W]
    connections (Conn s) = s

parseTile :: Char -> Tile
parseTile '#' = Wall
parseTile '.' = Empty
parseTile '|' = Conn $ Set.fromList [N, S]
parseTile '-' = Conn $ Set.fromList [E, W]
parseTile 'F' = Conn $ Set.fromList [E, S]
parseTile '7' = Conn $ Set.fromList [S, W]
parseTile 'L' = Conn $ Set.fromList [N, E]
parseTile 'J' = Conn $ Set.fromList [N, W]

getBoardPrintTime :: Mainboard -> IO Int
getBoardPrintTime mainboard = sum . map (uncurry (*) . (((+ 1) . uncurry (+) . first (* 1000)) *** getPrintTime)) <$> getAssocs mainboard
  where
    getPrintTime :: Tile -> Int
    getPrintTime (Conn s) = case Set.elems s of
      [N, S] -> 2
      [E, W] -> 3
      [E, S] -> 5
      [S, W] -> 7
      [N, E] -> 11
      [N, W] -> 13
    getPrintTime _ = 0
