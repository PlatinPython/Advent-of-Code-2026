import Control.Arrow (first, second, (***))
import Criterion.Main (bench, defaultMain, nfIO)
import Data.Array (Array, accum, bounds, (!))
import Data.Array.Unboxed (assocs, indices, listArray)
import Data.List (transpose)
import Data.Maybe (listToMaybe)

main :: IO ()
main =
  defaultMain
    [ bench "Day 09 Part 1" $ nfIO $ part1 "day09/input.txt",
      bench "Day 09 Part 2" $ nfIO $ part2 "day09/input.txt"
    ]

type Pos = (Int, Int)

type Bounds = (Pos, Pos)

type Mainboard = Array Pos Char

part1 :: String -> IO Int
part1 file = do
  input <- lines <$> readFile file
  let (Just xSize, ySize) = (length <$> listToMaybe input, length input)
  let mainboard = listArray ((0, 0), (xSize - 1, ySize - 1)) (concat . transpose $ input)
  return . sum . map (uncurry (*) . (((+ 1) . uncurry (+) . first (* 1000)) *** getPrintTime)) . assocs . converge updateMainboard $ mainboard
  where
    converge :: (Eq a) => (a -> a) -> a -> a
    converge = until =<< ((==) =<<)
    getDeductions :: Mainboard -> [(Pos, Maybe Char)]
    getDeductions mainboard = do
      let poss = filter ((== '.') . (mainboard !)) . indices $ mainboard
      let neighbors = zip poss . map (getTrace . map (replaceObs . fmap (mainboard !)) . fmap (guarded (not . checkOutOfBounds (bounds mainboard))) . dirs) $ poss
      neighbors
      where
        replaceObs :: Maybe Char -> Maybe Char
        replaceObs (Just '#') = Nothing
        replaceObs e = e
    applyDeductions :: Char -> Maybe Char -> Char
    applyDeductions e Nothing = e
    applyDeductions '.' (Just d) = d
    updateMainboard :: Mainboard -> Mainboard
    updateMainboard mainboard = accum applyDeductions mainboard $ getDeductions mainboard

part2 :: String -> IO Int
part2 file = undefined

dirs :: Pos -> [Pos]
dirs pos = [second (subtract 1), first (+ 1), second (+ 1), first (subtract 1)] <*> [pos]

checkOutOfBounds :: Bounds -> Pos -> Bool
checkOutOfBounds ((minX, minY), (maxX, maxY)) (x, y) = x < minX || y < minY || x > maxX || y > maxY

guarded :: (a -> Bool) -> a -> Maybe a
guarded check a =
  if check a
    then
      Just a
    else
      Nothing

getTrace :: [Maybe Char] -> Maybe Char
getTrace [_, Nothing, _, Nothing] = Just '|'
getTrace [Just n, _, Just s, _] | (n == '|' || n == 'F' || n == '7') && (s == '|' || s == 'L' || s == 'J') = Just '|'
getTrace [Just n, Nothing, _, Just w] | (n == '.' || n == '|' || n == 'F' || n == '7') && (w == '|' || w == '7' || w == 'J') = Just '|'
getTrace [Just n, Just e, _, Nothing] | (n == '.' || n == '|' || n == 'F' || n == '7') && (e == '|' || e == 'F' || e == 'L') = Just '|'
getTrace [Just n, Just e, _, Just w] | (n == '.' || n == '|' || n == 'F' || n == '7') && (e == '|' || e == 'F' || e == 'L') && (w == '|' || w == '7' || w == 'J') = Just '|'
getTrace [_, Nothing, Just s, Just w] | (s == '.' || s == '|' || s == 'L' || s == 'J') && (w == '|' || w == '7' || w == 'J') = Just '|'
getTrace [_, Just e, Just s, Nothing] | (e == '|' || e == 'F' || e == 'L') && (s == '.' || s == '|' || s == 'L' || s == 'J') = Just '|'
getTrace [_, Just e, Just s, Just w] | (e == '|' || e == 'F' || e == 'L') && (s == '.' || s == '|' || s == 'L' || s == 'J') && (w == '|' || w == '7' || w == 'J') = Just '|'
getTrace [Nothing, _, Nothing, _] = Just '-'
getTrace [_, Just e, _, Just w] | (e == '-' || e == '7' || e == 'J') && (w == '-' || w == 'F' || w == 'L') = Just '-'
getTrace [Nothing, Just e, Just s, _] | (e == '.' || e == '-' || e == '7' || e == 'J') && (s == '-' || s == 'F' || s == '7') = Just '-'
getTrace [Just n, Just e, Nothing, _] | (n == '-' || n == 'L' || n == 'J') && (e == '.' || e == '-' || e == '7' || e == 'J') = Just '-'
getTrace [Just n, Just e, Just s, _] | (n == '-' || n == 'L' || n == 'J') && (e == '.' || e == '-' || e == '7' || e == 'J') && (s == '-' || s == 'F' || s == '7') = Just '-'
getTrace [Nothing, _, Just s, Just w] | (s == '-' || s == 'F' || s == '7') && (w == '.' || w == '-' || w == 'F' || w == 'L') = Just '-'
getTrace [Just n, _, Nothing, Just w] | (n == '-' || n == 'L' || n == 'J') && (w == '.' || w == '-' || w == 'F' || w == 'L') = Just '-'
getTrace [Just n, _, Just s, Just w] | (n == '-' || n == 'L' || n == 'J') && (s == '-' || s == 'F' || s == '7') && (w == '.' || w == '-' || w == 'F' || w == 'L') = Just '-'
getTrace [Nothing, _, _, Nothing] = Just 'F'
getTrace [Just n, _, _, Nothing] | n == '-' || n == 'L' || n == 'J' = Just 'F'
getTrace [Nothing, _, _, Just w] | w == '|' || w == '7' || w == 'J' = Just 'F'
getTrace [Just n, _, _, Just w] | (n == '-' || n == 'L' || n == 'J') && (w == '|' || w == '7' || w == 'J') = Just 'F'
getTrace [_, Just e, Just s, _] | (e == '-' || e == '7' || e == 'J') && (s == '|' || s == 'L' || s == 'J') = Just 'F'
getTrace [Nothing, Nothing, _, _] = Just '7'
getTrace [Just n, Nothing, _, _] | n == '-' || n == 'L' || n == 'J' = Just '7'
getTrace [Nothing, Just e, _, _] | e == '|' || e == 'F' || e == 'L' = Just '7'
getTrace [Just n, Just e, _, _] | (n == '-' || n == 'L' || n == 'J') && (e == '|' || e == 'F' || e == 'L') = Just '7'
getTrace [_, _, Just s, Just w] | (s == '|' || s == 'L' || s == 'J') && (w == '-' || w == 'F' || w == 'L') = Just '7'
getTrace [_, _, Nothing, Nothing] = Just 'L'
getTrace [_, _, Just s, Nothing] | s == '-' || s == 'F' || s == '7' = Just 'L'
getTrace [_, _, Nothing, Just w] | w == '|' || w == '7' || w == 'J' = Just 'L'
getTrace [_, _, Just s, Just w] | (s == '-' || s == 'F' || s == '7') && (w == '|' || w == '7' || w == 'J') = Just 'L'
getTrace [Just n, Just e, _, _] | (n == '|' || n == 'F' || n == '7') && (e == '-' || e == '7' || e == 'J') = Just 'L'
getTrace [_, Nothing, Nothing, _] = Just 'J'
getTrace [_, Just e, Nothing, _] | e == '|' || e == 'F' || e == 'L' = Just 'J'
getTrace [_, Nothing, Just s, _] | s == '-' || s == 'F' || s == '7' = Just 'J'
getTrace [_, Just e, Just s, _] | (e == '|' || e == 'F' || e == 'L') && (s == '-' || s == 'F' || s == '7') = Just 'J'
getTrace [Just n, _, _, Just w] | (n == '|' || n == 'F' || n == '7') && (w == '-' || w == 'F' || w == 'L') = Just 'J'
getTrace _ = Nothing

getPrintTime :: Char -> Int
getPrintTime '|' = 2
getPrintTime '-' = 3
getPrintTime 'F' = 5
getPrintTime '7' = 7
getPrintTime 'L' = 11
getPrintTime 'J' = 13
getPrintTime _ = 0
