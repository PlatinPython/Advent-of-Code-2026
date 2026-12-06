import Control.Arrow ((&&&))
import Control.Lens (view, _1)
import Criterion.Main (bench, defaultMain, nfIO)
import Data.Array ((!))
import Data.Either (fromRight)
import Data.Function (on)
import Data.Graph (Graph, Vertex, graphFromEdges, vertices)
import Data.IntMap (IntMap)
import Data.IntMap qualified as IM (assocs, elems, fromList, insert, notMember, singleton, (!))
import Data.IntSet (IntSet)
import Data.IntSet qualified as IS (delete, foldr, fromList)
import Data.List (groupBy, minimumBy, sortOn)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq (ViewL (EmptyL, (:<)), fromList, singleton, sortOn, viewl, (|>))
import Data.Set (Set)
import Data.Set qualified as S (findMin, fromList, intersection)
import Text.Parsec (char, parse, sepBy1)
import Text.Parsec.String (Parser)
import Text.ParserCombinators.Parsec.Number (int)

main :: IO ()
main =
  defaultMain
    [ bench "Day 06 Part 1" $ nfIO $ part1 "day06/input.txt",
      bench "Day 06 Part 2" $ nfIO $ part2 "day06/input.txt"
    ]

type Pos = (Int, Int)

type Dists = IntMap (IntMap Int)

type Refs = IntMap Pos

part1 :: String -> IO Int
part1 file = do
  (graph, nodeFromVertex, _) <- parseGraph file
  return . view _1 . nodeFromVertex . center $ graph
  where
    center :: Graph -> Vertex
    center graph = do
      fst . minimumBy (compare `on` snd) . map (id &&& maximum . IM.elems . bfsDistances graph) . vertices $ graph

part2 :: String -> IO Pos
part2 file = do
  (graph, _, vertexFromKey) <- parseGraph file
  let ap = (47, 30)
  let bp = (29, 59)
  let cp = (56, 35)
  let Just a = vertexFromKey 1
  let Just b = vertexFromKey 2
  let Just c = vertexFromKey 3
  let dists = IM.fromList . map (id &&& bfsDistances graph) . vertices $ graph
  let Just q = vertexFromKey 2026
  let (refs, _) = until (\(rs, _) -> (== 1) . length . triangulate dists rs $ q) (uncurry . updateRefs $ dists) $ (IM.fromList [(a, ap), (b, bp), (c, cp)], flip (foldr IS.delete) [a, b, c] . IS.fromList . vertices $ graph)
  return . S.findMin . triangulate dists refs $ q
  where
    updateRefs :: Dists -> Refs -> IntSet -> (Refs, IntSet)
    updateRefs dists refs vs =
      case IS.foldr step Nothing vs of
        Nothing -> error "No new refs"
        Just (v, p) -> (IM.insert v p refs, IS.delete v vs)
      where
        step :: Vertex -> Maybe (Vertex, Pos) -> Maybe (Vertex, Pos)
        step v found =
          case found of
            Just _ -> found
            Nothing -> do
              let ps = triangulate dists refs v
              if (== 1) . length $ ps then Just (v, S.findMin ps) else Nothing
    triangulate :: Dists -> Refs -> Vertex -> Set Pos
    triangulate dists refs v = foldl1 S.intersection . map (\(k, p) -> ring p (dists IM.! k IM.! v)) . IM.assocs $ refs
    ring :: Pos -> Int -> Set Pos
    ring (x, y) d = S.fromList [(x, y) | dx <- [0 .. d], let dy = d - dx, x <- [x + dx, x - dx], y <- [y + dy, y - dy]]

parseGraph :: String -> IO (Graph, Vertex -> (Int, Int, [Int]), Int -> Maybe Vertex)
parseGraph file = buildGraph . concat . fromRight [] . mapM (parse parseConnections file) . lines <$> readFile file

buildGraph :: [(Int, Int)] -> (Graph, Vertex -> (Int, Int, [Int]), Int -> Maybe Vertex)
buildGraph = graphFromEdges . map ((\(v : _, cs) -> (v, v, cs)) . unzip) . groupBy ((==) `on` fst) . sortOn fst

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

parseConnections :: Parser [(Int, Int)]
parseConnections = do
  v <- int
  char '-'
  cs <- int `sepBy1` char ','
  return $ [(v,), (,v)] <*> cs
