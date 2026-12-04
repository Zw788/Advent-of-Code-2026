main :: IO ()
main = do
    txt <- readFile "aoc2026_input.txt"
    
    let a = lines txt
    print (sum [part1 1 x | x <- a])

    let b = concat a
    print (part1 1 b)
    
    putStrLn "\n"
    return ()
-------------------------------------------------------------------------

matching :: String -> String -> String
matching x "" = x
matching "" y = ""
matching x y = [if a /= b && a /= '?' && b /= '?' then '@' else go a b | (a, b) <- zip x' y']
  where
    m = min (length x) (length y)
    x' = take m x
    y' = take m y
    go a b
        | a == b = a
        | a == '?' = b
        | b == '?' = a

fitting :: String -> String -> Bool
fitting "" s = False
fitting s "" = True
fitting s' s
    | '@' `notElem` z = fitting z (drop (length z) s)
    | otherwise = False
  where
    z = matching s' s

part1 :: Int -> String -> Int
part1 0 s = 1
part1 i "" = i
part1 i s
    | i == length s = i
    | fitting x y = i
    | otherwise = part1 (i + 1) s
  where
    (x, y) = splitAt i s
