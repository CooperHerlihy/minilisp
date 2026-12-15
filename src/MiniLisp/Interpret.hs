{-# LANGUAGE OverloadedStrings #-}

module MiniLisp.Interpret
    ( Context
    , ctxtNew
    , ctxtAddVar
    , ctxtGetVar
    , execute
    , interpret
    ) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.HashMap.Strict as HashMap

import MiniLisp.Parse

newtype Context = Context { ctxtVars :: (HashMap.HashMap Text Double) }

ctxtNew :: Context
ctxtNew = Context HashMap.empty

ctxtAddVar :: Text -> Double -> Context -> Context
ctxtAddVar name value = Context . (HashMap.insert name value) . ctxtVars

ctxtGetVar :: Text -> Context -> Maybe Double
ctxtGetVar name = (HashMap.lookup name) . ctxtVars

execute :: Context -> Ast -> Either Text (Context, Double)
execute ctxt ast = case run ast ctxt of
    RunErr msg -> Left msg
    RunOk val newCtxt -> Right (newCtxt, val)

interpret :: Context -> Text -> Either Text (Context, Double)
interpret ctxt text = case parse text of
    Left msg -> Left msg
    Right asts -> case runSequence run asts ctxt of
        RunErr msg -> Left msg
        RunOk val newCtxt -> Right (newCtxt, val)

data RunResult a = RunErr Text | RunOk a Context

type Runner a = (Context -> RunResult a)

run :: Ast -> Runner Double

run (AstDefvar identifier ast) = runAndThen (\val newCtxt -> RunOk val (ctxtAddVar identifier val newCtxt)) (run ast)

run (AstAdd []) = RunOk 0.0
run (AstAdd args) = runTransform (foldl1 (+)) (runMap (\arg -> run arg) args)
run (AstSub []) = RunOk 0.0
run (AstSub args) = runTransform (foldl1 (-)) (runMap (\arg -> run arg) args)
run (AstMul []) = RunOk 1.0
run (AstMul args) = runTransform (foldl1 (*)) (runMap (\arg -> run arg) args)
run (AstDiv []) = RunOk 1.0
run (AstDiv args) = runTransform (foldl1 (/)) (runMap (\arg -> run arg) args)

run (AstLiteral val) = RunOk val

run (AstIdentifier identifier) = \ctxt -> case ctxtGetVar identifier ctxt of
    Nothing -> RunErr $ "Unknown identifier \"" <> identifier <> "\"\n"
    Just val -> RunOk val ctxt

runMany :: Runner a -> Runner [a]
runMany r = runDefault [] (runSome r)

runSome :: Runner a -> Runner [a]
runSome r = runAndThen (\val -> runTransform (val:) (runMany r)) r

runDefault :: a -> Runner a -> Runner a
runDefault def r ctxt = case r ctxt of
    RunErr _ -> RunOk def ctxt
    RunOk val newCtxt -> RunOk val newCtxt

runSequence :: (a -> Runner b) -> [a] -> Runner b
runSequence _ [] = \_ -> RunErr "Nothing to sequence\n"
runSequence f (a:[]) = (f a)
runSequence f (a:rest) = runConst (runSequence f rest) (f a)

runConst :: Runner b -> Runner a -> Runner b
runConst r = runAndThen $ const r

runMap :: (a -> Runner b) -> [a] -> Runner [b]
runMap _ [] = RunOk []
runMap f (a:as) = runAndThen (\val -> runTransform (val:) (runMap f as)) (f a)

runTransform :: (a -> b) -> Runner a -> Runner b
runTransform f = runAndThen (RunOk . f)

runAndThen :: (a -> Runner b) -> Runner a -> Runner b
runAndThen f r ctxt = case r ctxt of
    RunErr msg -> RunErr msg
    RunOk output newCtxt -> (f output) newCtxt
