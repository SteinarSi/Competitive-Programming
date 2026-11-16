data Food = INGRDNT String | OP String Food Food

main :: IO ()
main = do
    (food,[]) <- parse . words <$> getLine
    let (bn,_,ret) = cook food 1
    putStr (unlines (ret <> ["BAKE " <> bn]))

cook :: Food -> Int -> (String,Int,[String])
cook (INGRDNT x) i0       = (x, i0, [])
cook (OP op arg1 arg2) i0 = (b3, i2+1, ret1 <> ret2 <> ["LOAD " <> b1, op <> " " <> b2, "STORE " <> b3])
  where
    (b1, i1, ret1) = cook arg1 i0
    (b2, i2, ret2) = cook arg2 i1
    b3 = "bowl_" <> show i2

parse :: [String] -> (Food,[String])
parse []       = error "bruh"
parse ("(":xs) = (OP op arg1 arg2, xs'')
  where
    (arg1,op:xs') = parse xs
    (arg2,")":xs'') = parse xs'
parse (x:xs)   = (INGRDNT x, xs)
