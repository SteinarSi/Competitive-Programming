import           Data.List (elemIndex)

main :: IO ()
main = do
    n:xs <- lines <$> getContents
    print (sum (map (parse (read n)) xs))

parse :: Double -> String -> Double
parse n [l,t] = fromIntegral base / n + bonus
  where
    Just base = elemIndex l "EDCBA"
    bonus = case t of
        _ | l > 'C' -> 0
        '1'         -> 0.05
        '2'         -> 0.025
        _           -> 0
