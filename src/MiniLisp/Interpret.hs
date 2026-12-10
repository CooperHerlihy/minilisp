module MiniLisp.Interpret
    ( Context
    , contextNew
    , contextAdd
    , contextGet
    , execute
    , executeSeq
    , interpret
    ) where

import qualified Data.HashMap.Strict as HashMap

import MiniLisp.Parse

data Context = Context (HashMap.HashMap String Double)

contextNew :: Context
contextNew = Context HashMap.empty

contextAdd :: String -> Double -> Context -> Context
contextAdd name value (Context hashMap) = Context (HashMap.insert name value hashMap)

contextGet :: String -> Context -> Maybe Double
contextGet name (Context valueMap) = HashMap.lookup name valueMap

execute :: Context -> Ast -> Maybe (Context, Double)

execute context (AstDefvar name valueAst) = do
    (newContext, value) <- execute context valueAst
    Just (contextAdd name value newContext, value)

execute context (AstAdd []) = do
    Just (context, 0)
execute context (AstAdd (onlyArg:[])) = do
    (newContext, val) <- execute context onlyArg
    Just (newContext, val)
execute context (AstAdd (firstArg:secondArg:[])) = do
    (firstContext, firstVal) <- execute context firstArg
    (secondContext, secondVal) <- execute firstContext secondArg
    Just (secondContext, firstVal + secondVal)
execute context (AstAdd (firstArg:secondArg:restArgs)) = do
    (firstContext, firstVal) <- execute context firstArg
    (secondContext, secondVal) <- execute firstContext secondArg
    execute secondContext (AstAdd ((AstLiteral (firstVal + secondVal)):restArgs))

execute context (AstSub []) = do
    Just (context, 0)
execute context (AstSub (onlyArg:[])) = do
    (newContext, val) <- execute context onlyArg
    Just (newContext, val)
execute context (AstSub (firstArg:secondArg:[])) = do
    (firstContext, firstVal) <- execute context firstArg
    (secondContext, secondVal) <- execute firstContext secondArg
    Just (secondContext, firstVal - secondVal)
execute context (AstSub (firstArg:secondArg:restArgs)) = do
    (firstContext, firstVal) <- execute context firstArg
    (secondContext, secondVal) <- execute firstContext secondArg
    execute secondContext (AstSub ((AstLiteral (firstVal - secondVal)):restArgs))

execute context (AstMul []) = do
    Just (context, 1)
execute context (AstMul (onlyArg:[])) = do
    (newContext, val) <- execute context onlyArg
    Just (newContext, val)
execute context (AstMul (firstArg:secondArg:[])) = do
    (firstContext, firstVal) <- execute context firstArg
    (secondContext, secondVal) <- execute firstContext secondArg
    Just (secondContext, firstVal * secondVal)
execute context (AstMul (firstArg:secondArg:restArgs)) = do
    (firstContext, firstVal) <- execute context firstArg
    (secondContext, secondVal) <- execute firstContext secondArg
    execute secondContext (AstMul ((AstLiteral (firstVal * secondVal)):restArgs))

execute context (AstDiv []) = do
    Just (context, 1)
execute context (AstDiv (onlyArg:[])) = do
    (newContext, val) <- execute context onlyArg
    Just (newContext, val)
execute context (AstDiv (firstArg:secondArg:[])) = do
    (firstContext, firstVal) <- execute context firstArg
    (secondContext, secondVal) <- execute firstContext secondArg
    Just (secondContext, firstVal / secondVal)
execute context (AstDiv (firstArg:secondArg:restArgs)) = do
    (firstContext, firstVal) <- execute context firstArg
    (secondContext, secondVal) <- execute firstContext secondArg
    execute secondContext (AstDiv ((AstLiteral (firstVal / secondVal)):restArgs))

execute context (AstName name) = do
    value <- contextGet name context
    Just (context, value)

execute context (AstLiteral value) = Just (context, value)

executeSeq :: Context -> [Ast] -> Maybe (Context, Double)
executeSeq _ [] = Nothing
executeSeq context (final:[]) = execute context final
executeSeq context (first:rest) = do
    (newContext, _) <- execute context first
    executeSeq newContext rest

interpret :: Context -> String -> Maybe (Context, Double)
interpret context text = do
    ast <- parse text
    executeSeq context ast
