module Semantics where
import Syntax
import Data.Maybe (isJust)

------------------------------------------------------------
-- Account lookup and update helpers
------------------------------------------------------------

lookupAccount :: AccountId -> Env -> Maybe Account
lookupAccount aid env = lookup aid (accounts env)

updateAccount :: AccountId -> Account -> Env -> Env
updateAccount aid acc env =
    let filtered = filter ((/= aid) . fst) (accounts env)
    in env { accounts = (aid, acc) : filtered }

------------------------------------------------------------
-- Transaction logging
------------------------------------------------------------

logTransaction :: Description -> Amount -> AccountId -> Env -> Env
logTransaction desc amt aid env =
    let t = Transaction desc amt aid
    in env { transactions = t : transactions env }

------------------------------------------------------------
-- Core operations
------------------------------------------------------------

semWithdraw :: Amount -> AccountId -> Env -> Env
semWithdraw amt aid env =
    case lookupAccount aid env of
        Nothing ->
            error ("Withdraw failed: account " ++ show aid ++ " does not exist")

        Just (Account id ty bal) ->
            let newBal = bal - amt
                acc'   = Account id ty newBal
                env'   = updateAccount id acc' env
            in logTransaction "withdraw" amt id env'

semDeposit :: Amount -> AccountId -> Env -> Env
semDeposit amt aid env =
    case lookupAccount aid env of
        Nothing ->
            error ("Deposit failed: account " ++ show aid ++ " does not exist")

        Just (Account id ty bal) ->
            let newBal = bal + amt
                acc'   = Account id ty newBal
                env'   = updateAccount id acc' env
            in logTransaction "deposit" amt id env'

semTransfer :: Amount -> AccountId -> AccountId -> Env -> Env
semTransfer amt from to env =
    case (lookupAccount from env, lookupAccount to env) of
        (Nothing, _) ->
            error ("Transfer failed: source account " ++ show from ++ " does not exist")

        (_, Nothing) ->
            error ("Transfer failed: destination account " ++ show to ++ " does not exist")

        (Just _, Just _) ->
            let env1 = semWithdraw amt from env
                env2 = semDeposit amt to env1
            in logTransaction ("transfer to " ++ show to) amt from env2

semMakePayment :: Amount -> AccountId -> AccountId -> Env -> Env
semMakePayment amt from to env =
    case (lookupAccount from env, lookupAccount to env) of
        (Nothing, _) ->
            error ("Payment failed: source account " ++ show from ++ " does not exist")

        (_, Nothing) ->
            error ("Payment failed: destination account " ++ show to ++ " does not exist")

        (Just _, Just _) ->
            let env1 = semWithdraw amt from env
                env2 = semDeposit amt to env1
            in logTransaction ("payment to " ++ show to) amt from env2

------------------------------------------------------------
-- Display operations (no state change)
------------------------------------------------------------

semDisplayTransactions :: Env -> Env
semDisplayTransactions env = env

semDisplay :: AccountId -> Env -> Env
semDisplay _ env = env

semDisplayT :: AccountId -> Env -> Env
semDisplayT _ env = env

------------------------------------------------------------
-- Statement evaluator
------------------------------------------------------------

evalStmt :: Stmt -> Env -> Env
evalStmt (CreateAccount ty aid) env =
    case lookupAccount aid env of
        Just _  -> error ("Account " ++ show aid ++ " already exists")
        Nothing ->
            let acc = Account aid ty 0
            in env { accounts = (aid, acc) : accounts env }

evalStmt (Withdraw amt aid) env = semWithdraw amt aid env
evalStmt (Deposit amt aid) env = semDeposit amt aid env
evalStmt (Transfer amt from to) env = semTransfer amt from to env
evalStmt (MakePayment amt from to) env = semMakePayment amt from to env
evalStmt DisplayTransactions env = semDisplayTransactions env
evalStmt (Display aid) env = semDisplay aid env
evalStmt (DisplayT aid) env = semDisplayT aid env

------------------------------------------------------------
-- Program evaluator
------------------------------------------------------------

evalProgram :: Program -> Env -> Env
evalProgram [] env = env
evalProgram (s:ss) env = evalProgram ss (evalStmt s env)