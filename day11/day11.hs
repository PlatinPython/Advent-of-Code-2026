import Control.Arrow ((&&&))
import Control.Monad (join)
import Criterion.Main (bench, defaultMain, nfIO)
import Data.Bool (bool)
import Data.Either (fromRight)
import Data.Function ((&))
import Data.List (sortOn)
import Text.Parsec (char, endBy1, newline, optionMaybe, string, try, (<|>))
import Text.Parsec.String (Parser, parseFromFile)
import Text.ParserCombinators.Parsec.Number (int)

main :: IO ()
main =
  defaultMain
    [ bench "Day 11 Part 1" $ nfIO $ part1 "day11/input.txt",
      bench "Day 11 Part 2" $ nfIO $ part2 "day11/input.txt"
    ]

data Op = Add Int | Sub Int

data Cond = Gt Int | Lt Int

type Instruction = (Op, Maybe Cond)

type Range = (Int, Int)

part1 :: String -> IO Int
part1 file = (2026 &) . foldl (flip (.)) id . map apply . fromRight [] <$> parseFromFile parseSoftware file
  where
    apply :: Instruction -> Int -> Int
    apply (op, Just cond) = join (bool id (applyOp op) . applyCond cond)
    apply (op, Nothing) = applyOp op
    applyOp :: Op -> Int -> Int
    applyOp (Add i) = (+ i)
    applyOp (Sub i) = (i -)
    applyCond :: Cond -> Int -> Bool
    applyCond (Gt i) = (> i)
    applyCond (Lt i) = (< i)

part2 :: String -> IO Int
part2 file = sum . map ((+ 1) . uncurry (flip (-))) . foldl (flip step) [(2026, 2026)] . reverse . fromRight [] <$> parseFromFile parseSoftware file
  where
    step :: Instruction -> [Range] -> [Range]
    step ins = foldl merge [] . sortOn fst . filter (uncurry (<=)) . concatMap (apply ins)
    apply :: Instruction -> Range -> [Range]
    apply (op, Just cond) = uncurry (applyCond cond) . (id &&& applyOp op)
    apply (op, Nothing) = (: []) . applyOp op
    applyOp :: Op -> Range -> Range
    applyOp (Add i) (lo, hi) = (lo - i, hi - i)
    applyOp (Sub i) (lo, hi) = (i - hi, i - lo)
    applyCond :: Cond -> Range -> Range -> [Range]
    applyCond (Lt i) (lo, hi) (lo', hi') = [(max lo i, hi), (lo', min hi' (i - 1))]
    applyCond (Gt i) (lo, hi) (lo', hi') = [(lo, min hi i), (max lo' (i + 1), hi')]
    merge :: [Range] -> Range -> [Range]
    merge [] r = [r]
    merge ((lo, hi) : rest) (lo', hi')
      | lo' <= hi || (lo' == hi + 1) = (lo, max hi hi') : rest
      | otherwise = (lo', hi') : (lo, hi) : rest

parseSoftware :: Parser [Instruction]
parseSoftware = endBy1 parseInstruction newline

parseInstruction :: Parser Instruction
parseInstruction = do
  string "acc = "
  op <- (try parseAdd) <|> (try parseSub)
  cond <- optionMaybe (try parseCond)
  return (op, cond)

parseAdd :: Parser Op
parseAdd = do
  string "acc + "
  i <- int
  return $ Add i

parseSub :: Parser Op
parseSub = do
  i <- int
  string " - acc"
  return $ Sub i

parseCond :: Parser Cond
parseCond = do
  string " if acc "
  op <- (try $ char '<') <|> (try $ char '>')
  char ' '
  i <- int
  return $ case op of
    '<' -> Lt i
    '>' -> Gt i
