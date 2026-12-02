main :: IO ()
main = do
    txt <- readFile "aoc2026_input.txt"
    print (part1 'r' txt)
    print (part2 "vbgyo" txt)
    putStrLn "\n"
    return ()

------------------------------------------------------------------------
transl :: Char -> Int
transl 'r' = 0
transl 'o' = 1
transl 'y' = 2
transl 'g' = 3
transl 'b' = 4
transl 'v' = 5

part1 :: Char -> String -> Int
part1 s "" = 0
part1 s (x : xs) = 6 - mod (transl s - transl x) 6 + part1 x xs

letterchange :: String -> Int
letterchange s = part1 'r' $ filter (`notElem` s) "vbgyo"

part2 :: String -> String -> Int
part2 notseen "" = letterchange notseen
part2 notseen (x : xs)
    | x `elem` notseen = part2 (filter (/= x) notseen) xs
    | otherwise = 6 + part2 notseen xs
