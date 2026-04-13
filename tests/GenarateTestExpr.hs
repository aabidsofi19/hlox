import System.Random

data Op = Add | Sub | Mul | Div deriving (Enum)

data Expr
  = Num Int
  | Bin Op Expr Expr

instance Show Op where
  show Add = "+"
  show Sub = "-"
  show Mul = "*"
  show Div = "/"

-- Pretty printer
pretty :: Expr -> String
pretty (Num n) = show n
pretty (Bin op l r) =
  "(" ++ pretty l ++ " " ++ show op ++ " " ++ pretty r ++ ")"

-- Random helpers
randomNum :: IO Expr
randomNum = Num <$> randomRIO (0, 1)

randomOp :: IO Op
randomOp = toEnum <$> randomRIO (0, 3)

-- Generate expression with EXACT number of operators
genExprSized :: Int -> IO Expr
genExprSized 0 = randomNum
genExprSized n = do
  op <- randomOp

  -- randomly split remaining operators between subtrees
  leftOps <- randomRIO (0, n - 1)
  let rightOps = n - 1 - leftOps

  left <- genExprSized leftOps
  right <- genExprSized rightOps

  return (Bin op left right)

main :: IO ()
main = do
  let size = 500000 -- 🔥 change this to make HUGE expressions
  expr <- genExprSized size
  writeFile "expressions.txt" ((pretty expr) ++ ";")

  putStrLn "Big expression written to big_expr.txt"
