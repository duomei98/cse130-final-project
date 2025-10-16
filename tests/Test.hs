import Control.Exception
import Test.Tasty
import Common
import Data.List (isInfixOf)
import qualified Language.Nano.Types as Nano
import qualified Language.Nano.Eval  as Nano
import Language.Nano.Types (Expr(..), Value(..), Type(..))
main :: IO ()
main = runTests [ unit ]

parse = Nano.parse

unwrap :: Either Nano.Error Nano.Value -> Nano.Value
unwrap (Right v) = v
unwrap (Left err) = error (Nano.errMsg err)
  -- deriving instance Eq Nano.Error
instance Eq Nano.Error where
  (==) e1 e2 = Nano.errMsg e1 == Nano.errMsg e2


listExpr :: [Int] -> Nano.Expr
listExpr = foldr (\x acc -> Nano.EBin Nano.Cons (Nano.EInt x) acc) Nano.ENil


unit :: Score -> TestTree
unit sc = testGroup "NANO"
  [ scoreTest (Nano.typeInfer []
              , EInt 42
              , Right TInt
              , 1
              , "TI - Int literal"), scoreTest (Nano.typeInfer []
              , EBool True
              , Right TBool
              , 1
              , "TI - Bool literal")

  ,scoreTest (Nano.typeInfer []
              , Nano.EInt 42
              , Right Nano.TInt
              , 1
              , "TI - Int literal")

  , scoreTest (Nano.typeInfer []
              , Nano.EBool True
              , Right Nano.TBool
              , 1
              , "TI - Bool literal")

  , scoreTest (Nano.typeInfer []
              , Nano.EIf (Nano.EBool True) (Nano.EInt 1) (Nano.EInt 0)
              , Right Nano.TInt
              , 1
              , "TI - if true then 1 else 0")

  , scoreTest (Nano.typeInfer []
              , Nano.EBin Nano.Cons (Nano.EInt 1) Nano.ENil
              , Right (Nano.TList Nano.TInt)
              , 1
              , "TI - 1 : nil")

-------------------------------------------------------------------------------------------------------------
-- Type checking test end here 
-------------------------------------------------------------------------------------------------------------
  , scoreTest (unwrap . Nano.eval env1
              , Nano.EVar "c1"
              , Nano.VInt 1
              , 2
              , "1a - c1")
  , scoreTest (unwrap . Nano.eval env1
              , Nano.EBin Nano.Mul
                  (Nano.EBin Nano.Minus (Nano.EInt 20) (Nano.EVar "c1"))
                  (Nano.EBin Nano.Plus  (Nano.EVar "c2") (Nano.EVar "c3"))
              , Nano.VInt 95
              , 3
              , "1a - (20-c1)*(c2+c3)")
  , failTest  (Nano.eval env2
              , Nano.EBin Nano.Plus (Nano.EVar "bt") (Nano.EVar "c3")
              , "type error"
              , 1
              , "1b - True + 3")
  , failTest  (Nano.eval env2
              , Nano.EBin Nano.Or (Nano.EVar "bt") (Nano.EVar "c3")
              , "type error"
              , 1
              , "1b - bt||c3")
  , scoreTest (unwrap . Nano.eval env2
              , Nano.EIf (Nano.EBin Nano.Lt (Nano.EInt 3) (Nano.EInt 3))
                  (Nano.EInt 2) (Nano.EInt 4)
              , Nano.VInt 4
              , 1
              , "1b - if (3 < 3) then 2 else 4")
  , scoreTest (unwrap . Nano.eval []
              , Nano.ELet "x" (Nano.EInt 4) (Nano.EVar "x")
              , Nano.VInt 4
              , 1
              , "1c - let x = 4 in x")
  , scoreTest (unwrap . Nano.eval []
              , Nano.EApp (Nano.ELam "x" (Nano.EBin Nano.Mul (Nano.EVar "x") (Nano.EVar "x"))) (Nano.EInt 5)
              , Nano.VInt 25
              , 2
              , "1d - (\\x -> x*x) 5")
  , scoreTest (unwrap . Nano.eval []
              , Nano.ELet "fac"
                  (Nano.ELam "n"
                    (Nano.EIf (Nano.EBin Nano.Eq (Nano.EVar "n") (Nano.EInt 0))
                      (Nano.EInt 1)
                      (Nano.EBin Nano.Mul (Nano.EVar "n")
                        (Nano.EApp (Nano.EVar "fac")
                          (Nano.EBin Nano.Minus (Nano.EVar "n") (Nano.EInt 1))))))
                  (Nano.EApp (Nano.EVar "fac") (Nano.EInt 10))
              , Nano.VInt 3628800
              , 1
              , "1e - let fac = (\\n -> if n == 0 then 1 else n * fac (n - 1)) in fac 10")
  , scoreTest (unwrap . Nano.eval Nano.prelude
              , Nano.EApp (Nano.EVar "head") (Nano.EBin Nano.Cons (Nano.EInt 1) Nano.ENil)
              , Nano.VInt 1
              , 1
              , "1f - head (1 , nil)")
  , scoreTest (unwrap . Nano.eval Nano.prelude
              , Nano.EApp (Nano.EVar "tail") (Nano.EBin Nano.Cons (Nano.EInt 1) Nano.ENil)
              , Nano.VNil
              , 1
              , "1f - tail (1 , nil)")

              --- This starts my own tests
  , scoreTest ( unwrap . Nano.eval Nano.prelude
              , Nano.ELet "len"
                  (Nano.ELam "xs" (Nano.ECase (Nano.EVar "xs")
                      [ (Nano.PNil, Nano.EInt 0)
                      , (Nano.PCons ("y") ( "ys"),
                          Nano.EBin Nano.Plus (Nano.EInt 1) (Nano.EApp (Nano.EVar "len") (Nano.EVar "ys")))
                      ]))
                  (Nano.EApp (Nano.EVar "len") (listExpr [1,2,3,4]))
              , Nano.VInt 4
              , 2
              , "1g - pattern match list length" )
  , scoreTest ( unwrap . Nano.eval Nano.prelude
              , Nano.ECase Nano.ENil
                  [ (Nano.PNil, Nano.EInt 42)
                  , (Nano.PCons "x" "xs", Nano.EInt 0)
                  ]
              , Nano.VInt 42
              , 1
              , "match empty list with PNil" )

  , scoreTest ( unwrap . Nano.eval Nano.prelude
              , Nano.ECase (listExpr [99])
                  [ (Nano.PNil, Nano.EInt 0)
                  , (Nano.PCons "h" "t", Nano.EVar "h")
                  ]
              , Nano.VInt 99
              , 1
              , "match 1-element list and extract head" )
  , scoreTest ( unwrap . Nano.eval Nano.prelude
              , Nano.ECase (listExpr [10, 20])
                  [ (Nano.PCons "x" "xs", Nano.EApp (Nano.EVar "head") (Nano.EVar "xs")) ]
              , Nano.VInt 20
              , 1
              , "match cons and get tail's head2" )
  , scoreTest ( unwrap . Nano.eval Nano.prelude
              , Nano.ELet "isEmpty"
                  (Nano.ELam "xs" (Nano.ECase (Nano.EVar "xs")
                      [ (Nano.PNil, Nano.EBool True)
                      , (Nano.PCons "h" "t", Nano.EBool False)
                      ]))
                  (Nano.EApp (Nano.EVar "isEmpty") Nano.ENil)
              , Nano.VBool True
              , 1
              , "define isEmpty and call it on []" )
  , scoreTest ( unwrap . Nano.eval Nano.prelude
              , Nano.ELet
                  "sumList"
                  (Nano.ELam "xs" (Nano.ECase (Nano.EVar "xs")
                      [ (Nano.PNil, Nano.EInt 0)
                      , (Nano.PCons "h" "t", Nano.EBin Nano.Plus (Nano.EVar "h")
                                                    (Nano.EApp (Nano.EVar "sumList") (Nano.EVar "t")))
                      ]))
              (Nano.EApp (Nano.EVar "sumList") (listExpr [1, 2, 3]))
              , Nano.VInt 6        -- expected value
              , 2                  -- points
              , "recursive sum using pattern matching"
              )
  , scoreTest ( unwrap . Nano.eval Nano.prelude
            , Nano.ECase (listExpr [])
                [ (Nano.PNil, Nano.EInt 0)
                , (Nano.PCons "x" "xs", Nano.EInt 1)
                ]
            , Nano.VInt 0
            , 1
            , "match empty list with PNil"
            )
  , scoreTest ( unwrap . Nano.eval Nano.prelude
            , Nano.ECase (listExpr [42])
                [ (Nano.PNil, Nano.EInt 0)
                , (Nano.PCons "x" "xs", Nano.EVar "x")
                ]
            , Nano.VInt 42
            , 1
            , "match single element list with head"
            )
  , scoreTest ( unwrap . Nano.eval Nano.prelude
            , Nano.ECase (Nano.EBool True)
                [ (Nano.PVar "x", Nano.EVar "x") ]
            , Nano.VBool True
            , 1
            , "match boolean True with variable pattern"
            )
  , scoreTest ( unwrap . Nano.eval Nano.prelude
            , Nano.ECase (Nano.EInt 99)
                [ (Nano.PVar "_", Nano.EInt 1) ]
            , Nano.VInt 1
            , 1
            , "match any value with wildcard pattern"
            )
  , fileTest  ( "tests/input/t1.hs"
              , Nano.VInt 45
              , 1 )
  , fileTest  ( "tests/input/t2.hs"
              , Nano.VInt 0
              , 1 )
  , fileTest  ( "tests/input/t3.hs"
              , Nano.VInt 2
              , 1 )
  , fileTestE ( "tests/input/t4.hs"
              , "bound"
              , 1 )
  , fileTest  ( "tests/input/t5.hs"
              , Nano.VInt 6
              , 2 )
  , failTest ( Nano.eval Nano.prelude
             , Nano.ECase (Nano.EInt 1)
                 [ (Nano.PNil, Nano.EInt 0) ]
             , "pattern"
             , 1
             , "fail: applying case on non-list value" )
  , fileTest ("tests/input/t1.hs",  Nano.VInt 45,        1)
  , fileTest ("tests/input/t2.hs",  Nano.VInt 0,         1)
  , fileTest ("tests/input/t3.hs",  Nano.VInt 2,         1)
  , fileTestE ("tests/input/t4.hs",  "bound",             1)
  , fileTest ("tests/input/t5.hs",  Nano.VInt 6,         1)
  , fileTest ("tests/input/t6.hs",  Nano.VInt 102,       2)
  , fileTest ("tests/input/t8.hs",  Nano.VInt 55,        2)
  , fileTest ("tests/input/t9.hs",  Nano.VInt 3628800,   2)
  , fileTest ("tests/input/t10.hs", Nano.VInt 110,       2)
  , fileTest ("tests/input/t11.hs", Nano.VInt 55,        2)
  , fileTest ("tests/input/t12.hs", Nano.VInt 3628800,   2)
  , fileTest ("tests/input/t13.hs", Nano.VInt 80,        2)
  , fileTest ("tests/input/t14.hs", Nano.valueList [Nano.VInt 1, Nano.VInt 6, Nano.VInt 7, Nano.VInt 8], 2)
  , fileTest ("tests/input/t15.hs", Nano.VBool False,    2)
  , fileTest ("tests/input/t16.hs", Nano.valueList [Nano.VInt 2, Nano.VInt 3, Nano.VInt 4, Nano.VInt 5], 3)
  , fileTest ("tests/input/t17.hs", Nano.VInt 10,        3)
  , fileTest ("tests/input/t18.hs", Nano.VInt 4,        3)
  , scoreTest ( unwrap . Nano.eval Nano.prelude
              , Nano.ELet
                  "sumList"
                  (Nano.ELam "xs" (Nano.ECase (Nano.EVar "xs")
                      [ (Nano.PNil, Nano.EInt 0)
                      , (Nano.PCons "h" "t", Nano.EBin Nano.Plus (Nano.EVar "h")
                                                    (Nano.EApp (Nano.EVar "sumList") (Nano.EVar "t")))
                      ]))
              (Nano.EApp (Nano.EVar "sumList") (listExpr [1, 2, 3]))
              , Nano.VInt 6        -- expected value
              , 2                  -- points
              , "recursive sum using pattern matching"
              )
  , scoreTest ( unwrap . Nano.eval Nano.prelude
            , Nano.ELet
                "prodList"
                (Nano.ELam "xs" (Nano.ECase (Nano.EVar "xs")
                    [ (Nano.PNil, Nano.EInt 1)
                    , (Nano.PCons "h" "t", Nano.EBin Nano.Mul (Nano.EVar "h")
                                                  (Nano.EApp (Nano.EVar "prodList") (Nano.EVar "t")))
                    ]))
            (Nano.EApp (Nano.EVar "prodList") (listExpr [2,3,4]))
            , Nano.VInt 24
            , 2
            , "recursive product using pattern matching"
            )
  , scoreTest ( unwrap . Nano.eval Nano.prelude
            , Nano.ELet
                "sumTail"
                (Nano.ELam "xs" (Nano.ECase (Nano.EVar "xs")
                    [ (Nano.PNil, Nano.EInt 0)
                    , (Nano.PCons "h" "t",
                        Nano.ECase (Nano.EVar "t")
                          [ (Nano.PNil, Nano.EInt 0)
                          , (Nano.PCons "h2" "t2",
                              Nano.EBin Nano.Plus (Nano.EVar "h2")
                                (Nano.EApp (Nano.EVar "sumTail") (Nano.EVar "t"))
                            )
                          ])
                    ]))
            (Nano.EApp (Nano.EVar "sumTail") (listExpr [5,5,5]))
            , Nano.VInt 10
            , 2
            , "pattern matching: sum of tail"
            )

  , scoreTest ( unwrap . Nano.eval Nano.prelude
            , Nano.ELet
                "hasTwo"
                (Nano.ELam "xs" (Nano.ECase (Nano.EVar "xs")
                    [ (Nano.PCons "h" "t",
                        Nano.ECase (Nano.EVar "t")
                          [ (Nano.PCons "h2" "t2", Nano.EBool True)
                          , (Nano.PNil, Nano.EBool False) ])
                    , (Nano.PNil, Nano.EBool False)
                    ]))
            (Nano.EApp (Nano.EVar "hasTwo") (listExpr [10, 20]))
            , Nano.VBool True
            , 2
            , "pattern matching: has at least two elements"
            )
  , scoreTest ( unwrap . Nano.eval Nano.prelude
            , Nano.ELet
                "firstOrZero"
                (Nano.ELam "xs" (Nano.ECase (Nano.EVar "xs")
                    [ (Nano.PNil, Nano.EInt 0)
                    , (Nano.PCons "h" "t", Nano.EVar "h")
                    ]))
            (Nano.EApp (Nano.EVar "firstOrZero") (listExpr [42, 99]))
            , Nano.VInt 42
            , 1
            , "pattern matching: extract head or zero"
            )
  ]
  where
    scoreTest :: (Show b, Eq b) => (a -> b, a, b, Int, String) -> TestTree
    scoreTest (f, x, r, n, msg) = scoreTest' sc (return . f, x, r, n, msg)

    failTest :: (Show b, Eq b) => (a -> b, a, String, Int, String) -> TestTree
    failTest (f, x, err, n, msg) = scoreTest' sc (expectError err (return . f), x, True, n, msg)

    fileTest (f, r, n)  = scoreTest' sc (Nano.execFile, f, r, n, "file: " ++ f)
    fileTestE (f, e, n) = scoreTest' sc (expectError e Nano.execFile, f, True, n, "file: " ++ f)


expectError :: (Show b) => String -> (a -> IO b) -> a -> IO Bool
expectError err f x = do { r <- f x; print r; return False }
                      `catch`
                      (return . isInfixOf err . Nano.errMsg)

env1 :: Nano.Env
env1 =
  [ ("c0", Nano.VInt 0)
  , ("c1", Nano.VInt 1)
  , ("c2", Nano.VInt 2)
  , ("c3", Nano.VInt 3)
  , ("c0", Nano.VInt 4)
  , ("c1", Nano.VInt 5)
  ]

env2 :: Nano.Env
env2 = env1 ++
  [ ("bt", Nano.VBool True)
  , ("bf", Nano.VBool False)
  ]