{-# LANGUAGE MultiWayIf #-}

import           Control.Arrow ((***))
import           Data.Function ((&))
import           Text.Printf   (printf)

main :: IO ()
main = do
    [n,m] <- map read . words <$> getLine
    let (perDie,r) = quotRem m n
        (perFace1,r1) = quotRem (perDie+1) 6
            & fromIntegral *** fromIntegral
        (perFace2,r2) = quotRem perDie 6
            & fromIntegral *** fromIntegral
    printf "%.6f\n" $ if
        | m < n     -> 0 :: Double
        | m < n*6   -> (fromIntegral (perDie+1) / 6) ^ r * (fromIntegral perDie / 6) ^ (n-r)
        | otherwise -> ((r1 / 6) * (perFace1+1) + ((6 - r1) / 6) * perFace1) ^ r * ((r2 / 6) * (perFace2+1) + ((6 - r2) / 6) * perFace2) ^ (n-r)
