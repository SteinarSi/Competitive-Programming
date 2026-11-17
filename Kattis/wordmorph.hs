import           Control.Applicative   (asum)
import           Control.Arrow         ((>>>))
import           Control.Monad         (guard)
import           Data.Bits             (popCount, setBit, (.&.), (.|.))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import qualified Data.Map.Strict       as M
import           Text.Printf           (printf)

main :: IO ()
main = do
    [s,t,xs] <- C.lines <$> C.getContents

    let dict = C.split ',' xs
        graph = dict
            & map (\x -> (x, do
                y <- dict
                let mask = foldl setBit 0 (filter (\i -> x C.!? i /= y C.!? i) [0..3])
                guard (popCount mask == 1)
                pure (mask,y)))
            & M.fromList

        morph :: Int -> C.ByteString -> Maybe [C.ByteString]
        morph mask x
            | x == t = Just [t]
            | otherwise = graph M.!? x
                <&> filter (\(m,y) -> mask .&. m == 0)
                <&> map (\(m,y) -> morph (mask .|. m) y)
                >>= asum
                <&> (x:)

    putStr $ case morph 0 s of
        Nothing -> "morph failed.\n"
        Just (w:ws) -> unlines (("initial: " <> C.unpack w) : zipWith (\i -> C.unpack >>> printf "step %d is: %s" i) [(0::Int)..] ws <> ["morph success!"])
