import Criterion.Main (bench, defaultMain, nfIO)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (fromRight)
import Data.Map (Map)
import Data.Map qualified as M (fromList, insert, (!))
import Data.Maybe (isJust)
import Data.SBV (AlgReal, SBV, SBool, Symbolic, getModelValue, sTuple, sat, solve, (.==))
import Data.SBV.Tuple (tuple, (^.), _1, _2)
import Text.Parsec (char, many, parse, string, try, upper, (<|>))
import Text.Parsec.String (Parser)
import Text.ParserCombinators.Parsec.Number (int)

main :: IO ()
main =
  defaultMain
    [ bench "Day 07 Part 1" $ nfIO $ part1 "day07/input.txt",
      bench "Day 07 Part 2" $ nfIO $ part2 "day07/input.txt"
    ]

data Location = Pos (Int, Int) | Offset (Int, Int) String | Halfway String String
  deriving (Show)

type Instructions = Map String Location

type SLocations = Map String (SBV (AlgReal, AlgReal))

part1 :: String -> IO (Maybe (Int, Int))
part1 file = locate "SHOVEL" . M.fromList . fromRight [] . mapM (parse parseInstruction file) . lines <$> readFile file
  where
    locate :: String -> Instructions -> Maybe (Int, Int)
    locate l map = check l . snd . go (isJust . check l) [l] $ map
      where
        check :: String -> Instructions -> Maybe (Int, Int)
        check l map = case map M.! l of
          Pos p -> Just p
          _ -> Nothing
        go :: (Instructions -> Bool) -> [String] -> Instructions -> ([String], Instructions)
        go cond _ map
          | cond map = ([], map)
        go _ [] map = ([], map)
        go cond stack@(l : ls) map =
          case map M.! l of
            Pos _ -> go cond ls map
            Offset (x, y) l' -> case map M.! l' of
              Pos (x', y') -> go cond ls . M.insert l (Pos (x + x', y + y')) $ map
              otherwise -> go cond (l' : stack) map
            Halfway a b -> case (map M.! a, map M.! b) of
              (Pos (xa, ya), Pos (xb, yb)) -> go cond ls . M.insert l (Pos ((xa + xb) `div` 2, (ya + yb) `div` 2)) $ map
              otherwise -> go cond (a : b : stack) map

part2 :: String -> IO (Maybe (AlgReal, AlgReal))
part2 file = do
  ins <- fromRight [] . mapM (parse parseInstruction file) . lines <$> readFile file
  fmap (getModelValue "X") . sat $ do
    locs <- fmap M.fromList . mapM define . nubOrd . concatMap extract $ ins
    solve $ concatMap (constrain locs) ins
  where
    define :: String -> Symbolic (String, SBV (AlgReal, AlgReal))
    define s = (s,) <$> sTuple s
    extract :: (String, Location) -> [String]
    extract (k, Pos _) = [k]
    extract (k, Offset _ v) = [k, v]
    extract (k, Halfway a b) = [k, a, b]
    constrain :: SLocations -> (String, Location) -> [SBool]
    constrain locs (k, Pos (x, y)) = [locs M.! k .== tuple (fromIntegral x, fromIntegral y)]
    constrain locs (k, Offset (x, y) v) =
      [ locs M.! k ^. _1 .== locs M.! v ^. _1 + fromIntegral x,
        locs M.! k ^. _2 .== locs M.! v ^. _2 + fromIntegral y
      ]
    constrain locs (k, Halfway a b) =
      [ 2 * locs M.! k ^. _1 .== locs M.! a ^. _1 + locs M.! b ^. _1,
        2 * locs M.! k ^. _2 .== locs M.! a ^. _2 + locs M.! b ^. _2
      ]

parseInstruction :: Parser (String, Location)
parseInstruction = do
  k <- many upper
  string " is "
  v <- foldl1 (<|>) . map try $ [parsePos, parseOffset, parseHalfway]
  return (k, v)

parsePos :: Parser Location
parsePos = do
  string "at "
  x <- int
  char ','
  y <- int
  return $ Pos (x, y)

parseOffset :: Parser Location
parseOffset = do
  x <- int
  char ','
  y <- int
  string " from "
  l <- many upper
  return $ Offset (x, y) l

parseHalfway :: Parser Location
parseHalfway = do
  string "between "
  a <- many upper
  string " and "
  b <- many upper
  return $ Halfway a b
