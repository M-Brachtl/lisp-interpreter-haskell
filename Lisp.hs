import qualified Data.Map as Map
import Text.Read (readMaybe)
-- import Data.Maybe (isJust)

tokenizeLisp :: String -> [String]
tokenizeLisp str = foldr (++) [] (map (l_sepParentheses) (words str))
    where
        l_sepParentheses word = filter (/="") (foldr (\c acc -> if c == '(' || c == ')' then "" : [c] : acc else (c : (head acc)) : tail acc) [""] word)

data Expression
    = Atom String
    | List [Expression]
    | Number Int
    | Function Func
    deriving (Show)

takeList :: ([String], Int) -> String -> ([String], Int)
takeList acc x
    | snd acc < 0 = acc --(x : fst acc, -1)
    | x == ")" = if snd acc == 0 then (fst acc, -1) else (x : fst acc, snd acc - 1)
    | x == "(" = (x : fst acc, snd acc + 1)
    | otherwise = (x : fst acc, snd acc)

validateTokens :: [String] -> Bool
validateTokens [t] = t /= "(" && t /= ")"
validateTokens tokens = l_validateTokens 0 tokens
    where
        l_validateTokens depth tokens =
            -- | depth < 0 = False
            case tokens of
                (token:rest)
                    | depth < 0 -> False
                    | token == "(" -> l_validateTokens (depth+1) rest
                    | token == ")" -> l_validateTokens (depth-1) rest
                    | depth > 0 -> l_validateTokens depth rest
                    | otherwise -> False
                [] -> depth == 0

buildAST :: [String] -> [Expression]
buildAST [] = []
buildAST (token:rest)
    | token == "(" = 
        let listContent = reverse (fst (foldl (takeList) ([], 0) (rest)))
        in List (buildAST listContent) : buildAST (drop (1 + length listContent) rest)
    | otherwise = Atom (token) : buildAST (rest)

parseLisp :: String -> [Expression]
parseLisp source
    | validateTokens unchecked_tokens = buildAST unchecked_tokens
    | otherwise = error "Not a valid symbolic expression"
    where unchecked_tokens = tokenizeLisp source



-- data Value
--     = Symbol String
--     | Number Int
--     | LispList [Value]
--     deriving (Show)
type Value = Expression

evalValue :: String -> Envir -> Value
evalValue str env = case readMaybe str :: Maybe Int of
    Just n -> Number n
    Nothing -> case Map.lookup str (bindings env) of
        Just (val, fn) -> case val of
            Just v -> v
            Nothing -> error "Symbol is not bound to any value"
        Nothing -> error "Symbol is not bound to any value"

addValues :: [Value] -> Value
addValues [] = Number 0
addValues ((Number x) : rest) = Number (x + case addValues rest of
    Number n -> n
    )
addValues vals = error "Error in function '+': cannot parameter is not a number"

data Func = UserFunc {
    params  :: [String],
    body    :: Expression,
    env     :: Envir
}
    | BuiltIn ([Value] -> Value)
instance Show Func where
  show (UserFunc params body _) = "UserFunc " ++ show params ++ " " ++ show body
  show (BuiltIn _) = "<builtin function>"

type LispEnv = Map.Map String (Maybe Value, Maybe Func)
data Envir = Envir {
    parent      :: Maybe Envir,
    bindings    :: LispEnv
}

globalEnv :: Envir
globalEnv = Envir Nothing (Map.fromList [
    ("+", (Nothing, Just (BuiltIn addValues))),
    ("t", (Just (Atom "T"), Nothing)),
    ("T", (Just (Atom "T"), Nothing)),
    ("nil", (Just (Atom "NIL"), Nothing)),
    ("NIL", (Just (Atom "NIL"), Nothing))
    ])

-- getBinding :: String -> Maybe (Maybe Value, Maybe Func)
-- getBinding symbol -> 

applyFn :: String -> [Value] -> Envir -> Value
applyFn op args env = case Map.lookup op (bindings env) of
    Just (_, fn_bind) -> case fn_bind of
        Just fn -> case fn of
            BuiltIn bi_fn -> bi_fn args
            UserFunc params body env -> evalAST (Envir (Just env) (Map.fromList (zip params (map (\a -> (Just a, Nothing)) args)))) body
        Nothing -> case parent env of
            Just parent_env -> applyFn op args parent_env
            Nothing -> error "No such function"
    Nothing -> case parent env of
        Just parent_env -> applyFn op args parent_env
        Nothing -> error "No such function"

assertSymbols [] = []
assertSymbols (x:xs) = case x of
    Atom a -> a : assertSymbols xs
    _ -> error "Only symbols are allowed"


evalAST :: Envir -> Expression -> Value
evalAST env (Atom atomic) = evalValue atomic env
evalAST _ (List []) = Atom "NIL"
evalAST env (List (op:args)) = case op of
    Atom operator
        | operator == "quote" -> head args
        | operator == "lambda" -> case args of
            ((List params):body:[]) -> Function (UserFunc (assertSymbols params) body env)
            _ -> error "Wrong lambda syntax"
        | operator == "if" -> case (evalAST env (head args)) of
            Atom a
                | a == "NIL" -> (evalAST env (head (tail (tail (args)))))
                | otherwise -> (evalAST env (head (tail (args))))
            _ -> (evalAST env (head (tail (args))))
        | otherwise -> applyFn operator (map (evalAST env) args) env
    _ -> error "Operator is not a symbol"

-- evaluate Nothing = Nothing
evaluate ast = evalAST globalEnv ast