main :: IO ()
main = do
    [l1,b1,l2,b2,x2] <- map read . words <$> getContents

    let a1 = l1 * b1 / 2
        a2 = l2 * b2 / 2

        l3 = l1 - x2
        b3 = b2 * (l3 / l2)
        a3 = l3 * b3 / 2

    print (a1 + a2 - a3)
