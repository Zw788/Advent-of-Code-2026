main :: IO ()
main = do
    txt <- readFile "aoc2026_input.txt"
    let a = counting . msort $ lines txt
    let (x, y) = part1n2 a
    print (y, x)

    putStrLn "\n"
    return ()

-- pivot :: (Ord a) => a -> [a] -> ([a], [a])
-- pivot p [] = ([], [])
-- pivot p (x : xs)
--     | null xs = if p > x then ([x], []) else ([], [x])
--     | otherwise = if p > x then (x : a, b) else (a, x : b)
--   where
--     (a, b) = pivot p xs
--
-- qsort :: (Ord a) => [a] -> [a]
-- qsort [] = []
-- qsort (a : xs) | null xs = [a]
-- qsort (a : b : xs) | null xs = if b > a then [a, b] else [b, a]
-- qsort (x : xs) = qsort a ++ [x] ++ qsort b
--   where
--     (a, b) = pivot x xs
--
--
merging :: (Ord a) => [a] -> [a] -> [a]
merging [] [] = []
merging x [] = x
merging [] y = y
merging (x : xs) (y : ys)
    | y >= x = x : merging xs (y : ys)
    | otherwise = y : merging (x : xs) ys

msort :: (Ord a) => [a] -> [a]
msort [] = []
msort [a] = [a]
msort [a, b] = if b > a then [a, b] else [b, a]
msort x = merging (msort a) (msort b)
  where
    a = take hf x
    b = drop hf x
    hf = div (length x) 2

cuthead :: Int -> [String] -> (Int, String, [String])
cuthead c [] = (c, "", [])
cuthead c [x] = (c + 1, x, [])
cuthead c (x : y : xs)
    | x /= y = (c + 1, x, y : xs)
    | otherwise = cuthead (c + 1) (y : xs)

counting :: [String] -> [(Int, String)]
counting [] = []
counting x = msort $ (a, b) : counting c
  where
    (a, b, c) = cuthead 0 x

part1n2 :: [(Int, String)] -> (Int, Int)
part1n2 [] = (0, 0)
part1n2 [a, b, c] = (prod [a, b, c], prod [a, b, c])
  where
    prod x = product $ map (read . snd) x
part1n2 (a : b : c : xs) = (x, y)
  where
    x = fst $ part1n2 [a, b, c]
    y = snd $ part1n2 (b : c : xs)
