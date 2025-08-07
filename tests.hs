import InterpretacaoEAnaliseEstaticaDelinguagens

-- 1 - x = 2; y = 3; x + y

test1 =
  Seq
    (Atr "x" (Lit 2))
    (Seq
      (Atr "y" (Lit 3))
      (Som (Var "x") (Var "y"))
    )

-- 2 - def inc = (lambda x . x + 1); x = 2; inc x

test2 =
  Seq
    (Atr "inc" (Lam "x" (Som (Var "x") (Lit 1))))
    (Seq
      (Atr "x" (Lit 2))
      (Apl (Var "inc") (Var "x"))
    )

-- 3 - x = 2; y = x

test3 =
  Seq
    (Atr "x" (Lit 2))
    (Atr "y" (Var "x"))

-- 4 - class myclass { x = 2 }; x = new myclass; y = x.x

test4 =
  Seq
    (ClassDecl "myclass" Nothing (Atr "x" (Lit 2)))
    (Seq
      (Atr "x" (New "myclass"))
      (Atr "y" (GetField (Var "x") "x"))
    )

-- 5 - class myclass { x = 2 }; x = new myclass; x.x = 3

test5 =
  Seq
    (ClassDecl "myclass" Nothing (Atr "x" (Lit 2)))
    (Seq
      (Atr "x" (New "myclass"))
      (SetField (Var "x") "x" (Lit 3))
    )

test6 =
  Seq
    -- 1. Declare the class "myclass"
    (ClassDecl "myclass" Nothing (
      Seq
        (Atr "x" (Lit 2)) -- field x = 2
        (Atr "xinc"
          (Lam "x" (Som (Var "x") (GetField (Var "self") "x")))
        )
    ))

    -- 2. Create a new instance and assign to "y"
    (Seq
      (Atr "y" (New "myclass"))

      -- 3. Apply y.xinc to 3 → should compute 3 + 2 = 5
      (Apl
        (GetField (Var "y") "xinc")
        (Lit 3)
      )
    )

-- instanceof
test7 =
  Seq
    (ClassDecl "myclass" Nothing (Atr "x" (Lit 2)))
    (Seq
      (Atr "obj" (New "myclass"))
      (InstanceOf (Var "obj") "myclass")
    )

-- if 
test8 =
    If (Eq (Lit 3) (Lit 3)) (Lit 42) (Lit 99)

-- else
test9 =
    If (Eq (Lit 3) (Lit 4)) (Lit 42) (Lit 99)

-- while
test10 =
  Seq
    (Atr "x" (Lit 0))
    (While
      (Not (Eq (Var "x") (Lit 10)))
      (Atr "x" (Som (Var "x") (Lit 1)))
    )

-- inheritance
test11 =
  Seq
    -- class Animal = (def speak = (lambda x . 3))
    (ClassDecl "Animal" Nothing (Atr "speak" (Lam "x" (Lit 3))))
    (Seq
      -- class Dog extends Animal = ()
      (ClassDecl "Dog" (Just "Animal") (Lit 0))
      (Seq
        -- def d = new Dog
        (Atr "d" (New "Dog"))
        -- d.speak
        (GetField (Var "d") "speak")
      )
    )

-- multi-termo function
test12 =
  Seq
  (Atr "func" (Lam "x" (Seq (Atr "y" (Lit 10)) (Som (Var "x") (Var "y")))))
  (Apl (Var "func") (Lit 3))


-- currying
test13 =
  Seq
    (Atr "AddXY" (Lam "x" (Lam "y" (Som (Var "x") (Var "y")))))
    (Seq
      (Atr "Add2" (Apl (Var "AddXY") (Lit 2)))
      (Apl (Var "Add2") (Lit 2))
      )

-- for loop
test14 =
  Seq
    (Atr "x" (Lit 0))                                  -- initialization
    (For
      (Nop)                                            -- no-op because x is already initialized
      (Not (Eq (Var "x") (Lit 10)))                   -- condition: x != 10
      (Atr "x" (Som (Var "x") (Lit 1)))               -- increment: x = x + 1
      Nop                                             -- body: do nothing
    )


-- Helper to run and print the result of tests
-- List of named tests
tests :: [(String, Termo)]
tests =
  [ ("test1", test1)
  , ("test2", test2)
  , ("test3", test3)
  , ("test4", test4)
  , ("test5", test5)
  , ("test6", test6)
  , ("test7", test7)
  , ("test8", test8)
  , ("test9", test9)
  , ("test10", test10)
  , ("test11", test11)
  , ("test12", test12)
  , ("test13", test13)
  , ("test14", test14)
  ]

-- Function to run a single test with name
runNamedTest :: (String, Termo) -> IO ()
runNamedTest (name, t) = do
  putStrLn $ "\nRunning " ++ name ++ "..."
  let (val, env) = at t
  putStrLn $ "Result: " ++ show val
  putStrLn $ "Env: " ++ show env

-- Run all tests
runAllTests :: IO ()
runAllTests = mapM_ runNamedTest tests

-- Main entry point
main :: IO ()
main = runAllTests


-- Example of running test1
-- main :: IO ()
-- main = runTest test1
