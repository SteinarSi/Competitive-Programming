main :: IO ()
main = do
    [xs,r] <- words <$> getLine

    let repeating = read r
        x = read (xs <> take 20 (cycle (reverse (take repeating (reverse xs)))))
        notRepeating = length (drop 1 (dropWhile (/='.') xs)) - repeating
        denominator = 10 ^ (repeating + notRepeating) - 10 ^ notRepeating
        nominator = round (x * 10 ^ (repeating + notRepeating) - x * 10 ^ notRepeating)
        d = gcd denominator nominator

    putStrLn (show (nominator `div` d) <> "/" <> show (denominator `div` d))
