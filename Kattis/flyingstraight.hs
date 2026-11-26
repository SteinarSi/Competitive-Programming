main :: IO ()
main = do
    [f,g,t] <- map read . words <$> getLine

    let θ = g*t / r
        (gx,gy) = (r * cos θ, r * sin θ)
        (fx,fy) = (r, f*t)

    print (sqrt ((gx - fx)^2 + (gy - fy)^2))

r :: Double
r = 6378137
