main :: IO ()
main = do
    alarm <- getLine
    awake <- getLine
    putStrLn $ if awake > alarm
        then "YES"
        else "NO"
