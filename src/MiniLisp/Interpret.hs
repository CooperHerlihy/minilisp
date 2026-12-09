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

execute context (AstAdd []) = Just (context, 0)
execute context (AstAdd (firstArg:restArgs)) = do
    (firstContext, firstVal) <- execute context firstArg
    (restContext, restVal) <- execute firstContext (AstAdd restArgs)
    Just (restContext, firstVal + restVal)

execute context (AstSub []) = Just (context, 0)
execute context (AstSub (firstArg:restArgs)) = do
    (firstContext, firstVal) <- execute context firstArg
    (restContext, restVal) <- execute firstContext (AstSub restArgs)
    Just (restContext, firstVal - restVal)

execute context (AstMul []) = Just (context, 1)
execute context (AstMul (firstArg:restArgs)) = do
    (firstContext, firstVal) <- execute context firstArg
    (restContext, restVal) <- execute firstContext (AstMul restArgs)
    Just (restContext, firstVal * restVal)

execute context (AstDiv []) = Just (context, 1)
execute context (AstDiv (firstArg:restArgs)) = do
    (firstContext, firstVal) <- execute context firstArg
    (restContext, restVal) <- execute firstContext (AstDiv restArgs)
    Just (restContext, firstVal / restVal)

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
