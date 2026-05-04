-- examples.hs
module Examples where
import Syntax
import Semantics

-- Example statements

s1 :: Stmt
s1 = ChooseAccount Savings

s2 :: Stmt
s2 = Deposit 100.0

s3 :: Stmt
s3 = Withdraw 25.0

s4 :: Stmt
s4 = MakePayment 10.0

-- Example program with the statements defined above
p1 :: Program
p1 = [s1, s2, s3, s4]

-- Print the program 
printP :: Program -> IO ()
printP p = putStrLn (printProg p)

-- Run the program using your semantics
runP :: Program -> IO ()
runP p = print (evaluate p)

main :: IO ()
main = do
    putStrLn "Program 1 (printed):"
    printP p1

    putStrLn "\nProgram 1 (evaluated):"
    runP p1