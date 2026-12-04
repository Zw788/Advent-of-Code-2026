import Data.Set (Set)
import Data.Set qualified as Set

main :: IO ()
main = do
    txt <- readFile "aoc2026_input.txt"
    let a = map treepos (lines txt)
    let bc = Set.fromList $ bcorners (length a) 0 a
    let part1 = sum [length (Set.intersection (Set.fromList (corners i x)) bc) | (i, x) <- zip [0 ..] a]

    print part1

    let coord = castid a
    let coordSet = Set.fromList coord
    let part2 = validpairs coord
    
    print (part1 + sum [1 | i <- part2, valid2 i coordSet])
    
    putStrLn "\n"
    return ()

------------------------------------------------------------------------
treepos :: String -> [Int]
treepos "" = []
treepos t = [i | (x, i) <- zip t [0 ..], x == '#']

corners :: Int -> [Int] -> [(Int, Int, Int)]
corners a [] = []
corners a [x] = []
corners a (x : xs) = [(a, x, y) | y <- xs] ++ corners a xs

bcorners :: Int -> Int -> [[Int]] -> [(Int, Int, Int)]
bcorners maxheight i [] = []
bcorners maxheight i (x : xs) = go i x ++ bcorners maxheight (i + 1) xs
  where
    go a [] = []
    go a [y] = []
    go a (y : ys) = [(a + y2 - y, y, y2) | y2 <- ys, (a + y2 - y) <= maxheight] ++ go a ys

------------------------------------------------------------------------

castid :: [[Int]] -> [(Int, Int)]
castid [] = []
castid x = go (zip [0 ..] x)
  where
    go [] = []
    go (y : ys) = map (fst y,) (snd y) ++ go ys

validpairs :: [(Int, Int)] -> [(Int, Int, Int, Int)]
validpairs [] = []
validpairs [a] = []
validpairs ((a, b) : xs) = [(a, b, c, d) | (c, d) <- xs, c <= (a + b) && (c > a) && (d > b)] ++ validpairs xs

valid2 :: (Int, Int, Int, Int) -> Set (Int, Int) -> Bool
valid2 (a, b, i, j) s = Set.member (a + j - b, b - i + a) s && Set.member (i + j - b, j - i + a) s
