main :: IO ()
main = getLine >>= putStrLn . solve [] []

solve :: [Char] -> [Char] -> [Char] -> String
solve ls rs []           = reverse ls <> rs
solve (_:ls) rs ('B':xs) = solve ls rs xs
solve (l:ls) rs ('L':xs) = solve ls (l:rs) xs
solve ls (r:rs) ('R':xs) = solve (r:ls) rs xs
solve ls rs (x:xs)       = solve (x:ls) rs xs
