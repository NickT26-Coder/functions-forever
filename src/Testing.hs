import Runtime

testPass :: String -> Value -> Bool
testPass code expected =
  case evalProgram newEnvironment code of
    Right (_, actual) -> actual == expected
    Left _ -> False

testFails :: String -> Bool
testFails code =
  case evalProgram newEnvironment code of
    Left _ -> True
    Right _ -> False

tests :: [Bool]
tests =
  [ testPass "2 + 3 * 4" (VNumber 14),
    testPass "2 * (3 + 5)" (VNumber 16),
    testPass "2 > 3" (VBoolean False),
    testPass "true & true;" (VBoolean True),
    testPass "true | false;" (VBoolean True),
    testFails "10 / 0",
    testFails "let x;",
    testPass "let x = 2;" (VNothing),
    testPass "let x = 2; x = 3;" (VNumber 3),
    testPass "let x = 2; let y = 3; x + y;" (VNumber 5),
    testPass "let x = 0; if (2 < 3) {x = 10;} x;" (VNumber 10),
    testFails "return 5;",
    testPass "def increment(x) {return x + 1;} increment(3)" (VNumber 4),
    testPass "let x = 10; while (x < 20) {x = x + 1;} x;" (VNumber 20)
  ]
