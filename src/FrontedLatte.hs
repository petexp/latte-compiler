-- Latte Fronted Checker
-- by Piotr Trzaskowski
{-# OPTIONS_GHC -fno-warn-unused-matches #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use lambda-case" #-}

module FrontedLatte where

import Prelude
import AbsLatte
import qualified Data.Map as Map
import Control.Monad.Trans.Except
import Control.Monad.Reader
import qualified Data.Set as Set
import Data.Maybe (isNothing)
import Control.Concurrent.STM (check)

type VarEnv = Map.Map Ident Type
data Env = Env
  { varTypes :: [VarEnv]  -- Stack of environments the one global the other 
                          -- Block local max size of stack is 2
                          -- one for current block and one for global
  , returnType :: Type    -- Return type of the current function
  , returned :: Bool      -- Whether the current block has returned a value
  , classEnv :: Map.Map Ident ClassE -- The class environment
  }

type Result a = ExceptT String (Reader Env) a

data ClassE = ClassE
  {
    classElemens :: VarEnv
  , classParent :: Maybe Ident
  }

predefFunctions :: VarEnv
predefFunctions = Map.fromList
  [ (Ident "printInt", Fun Nothing (Void Nothing) [Int Nothing])
  , (Ident "printString", Fun Nothing (Void Nothing) [Str Nothing])
  , (Ident "error", Fun Nothing (Void Nothing) [])
  , (Ident "readInt", Fun Nothing (Int Nothing) [])
  , (Ident "readString", Fun Nothing (Str Nothing) [])
  ]

runTypeCheckProgram :: Program -> Either String ()
runTypeCheckProgram x =
  let env = Env { varTypes = [Map.empty], returnType = Void Nothing,
                  returned = False, classEnv = Map.empty }
      res = runReader (runExceptT (typeCheckProgram x)) env
  in res

typeCheckProgram :: Program -> Result ()
typeCheckProgram (Program _ topdefs) = do
  -- First phase: Collect all function names
  env <- collectFunctionNames topdefs
  envClasses <- foldM collectClass Map.empty topdefs

    -- Check if there is a function main that returns int and takes no arguments
  let mainIdent = Ident "main"
  let mainType = Fun Nothing (Int Nothing) []
  case Map.lookup mainIdent (head (varTypes env)) of
    Just t -> if eqType t mainType
                then return ()
                else throwE $ "Function main has incorrect type: expected "
                ++ showType mainType ++ ", but got " ++ showType t
    Nothing -> throwE "Function main is not defined"

  -- Combine predefined functions with user-defined functions
  let combinedEnv = Env { varTypes =
    [Map.union (head (varTypes env)) predefFunctions],
    returnType = Void Nothing, returned = False, classEnv = envClasses }
  -- Second phase: Type-check each function
  local (const combinedEnv) $ mapM_ typeCheckTopDef topdefs

collectFunctionNames :: [TopDef] -> Result Env
collectFunctionNames topdefs = do
  varTypes <- foldM addFn Map.empty topdefs
  return Env { varTypes = [varTypes], returnType = Void Nothing,
                returned = False, classEnv = Map.empty }
  where
    addFn :: VarEnv -> TopDef -> Result VarEnv
    addFn env (TDefFun p (FnDefNoR pos ident args block)) =
      addFn env (TDefFun p (FnDef pos (Void pos) ident args block))
    addFn env (TDefFun p fun@(FnDef pos returnType ident args _)) = do
      funType <- typeCheckFunction env fun
      when (Map.member ident predefFunctions) $
          throwE $ "Function " ++ showIdent ident ++ " at " ++ showPackedPos pos
                          ++ " is a predefined function and cannot be redefined"
      return $ Map.insert ident funType env
    addFn env (TDefCl _ _) = return env

typeCheckFunction :: VarEnv -> FnDef -> Result Type
typeCheckFunction env (FnDef pos type_ ident args block) = do
  let argTypes = map (\(Arg _ type_ _) -> type_) args
      funType = Fun pos type_ argTypes
  let argNames = map (\(Arg _ _ ident) -> ident) args
      uniqueArgNames = Set.fromList argNames
  when (length argNames /= Set.size uniqueArgNames) $
    throwE $ "Function " ++ showIdent ident
                   ++ " at " ++ showPackedPos pos
                   ++ " has repeated argument names"
  when (Map.member ident env) $
    throwE $ "Function " ++ showIdent ident ++ " at " ++ showPackedPos pos
                   ++ " is already defined"
                   ++ " at " ++ showPackedPos (hasPosition $ env Map.! ident)
  return funType

collectClass :: Map.Map Ident ClassE -> TopDef -> Result (Map.Map Ident ClassE)
collectClass env (TDefCl pos (ClDef p ident classItems)) = do
  classElements <- foldM (collectClassBlock ident) Map.empty classItems
  return $ Map.insert ident (ClassE classElements Nothing) env
collectClass env (TDefCl pos (ClDefIn p ident baseIdent classItems)) = do
  classElements <- foldM (collectClassBlock ident) Map.empty classItems
  return $ Map.insert ident (ClassE classElements (Just baseIdent)) env
collectClass env (TDefFun _ _) = return env

collectClassBlock :: Ident -> VarEnv -> ClBlock -> Result VarEnv
collectClassBlock className env (ClBFn _ fun@(FnDef pos type_ ident args _)) = do
  funType <- typeCheckFunction env fun
  return $ Map.insert ident funType env
collectClassBlock className env (ClBFn _ fun@(FnDefNoR pos ident args bl)) = do
  collectClassBlock className env (ClBFn pos (FnDef pos (Void pos) ident args bl))
collectClassBlock className env (ClBDec pos arg) = do
  let (ident, type_) = case arg of
                Arg p t i -> (i, t)
  when (Map.member ident env) $
    throwE $ "Variable " ++ showIdent ident ++ " at " ++ showPackedPos pos
                    ++ " is already declared in class " ++ showIdent className
  return $ Map.insert ident type_ env

ifIdentIsIntClassOrAncestors :: BNFC'Position ->  Ident -> Ident -> Result (Maybe Type)
ifIdentIsIntClassOrAncestors pos class_ident ident = do
  env <- asks classEnv
  case Map.lookup class_ident env of
    Just (ClassE classElements parent) -> do
      if Map.member ident classElements
        then return $ Just (classElements Map.! ident)
      else case parent of
        Just parentIdent -> ifIdentIsIntClassOrAncestors pos parentIdent ident
        Nothing -> return Nothing
    Nothing -> throwE $ "Undeclared class3 " ++ showIdent class_ident ++ " at "
                          ++ showPackedPos pos

ifClassIsAncestor :: Ident -> Ident -> Result Bool
ifClassIsAncestor class_ident ancestor_ident = do
  env <- asks classEnv
  case Map.lookup class_ident env of
    Just (ClassE _ parent) -> do
      case parent of
        Just parentIdent -> do
          if parentIdent == ancestor_ident
            then return True
          else ifClassIsAncestor parentIdent ancestor_ident
        Nothing -> return False

typeCheckTopDef :: TopDef -> Result ()
typeCheckTopDef (TDefFun p (FnDef pos type_ ident args block)) = do
  env <- ask
  let argTypes = map (\(Arg _ type_ _) -> type_) args
  mapM_ checkIfCorrectType argTypes
  checkIfCorrectType type_
  let env' = Env { varTypes =
      Map.fromList (map (\(Arg _ type_ ident) -> (ident, type_)) args)
      : varTypes env,
      returnType = type_, returned = False, classEnv = classEnv env }
  -- Type check the function body
  env'' <- local (const env') $ typeCheckBlock block
  -- Check if the function returns a value
  unless (returned env'' || eqType type_ (Void Nothing)) $
    throwE $ "Function " ++ showIdent ident ++ " at " ++ showPackedPos pos
              ++ " may not return a value"
typeCheckTopDef (TDefFun p (FnDefNoR pos ident args block)) =
  typeCheckTopDef (TDefFun p (FnDef pos (Void pos) ident args block))
typeCheckTopDef (TDefCl _ (ClDef _ class_name clblocks)) = do
  mapM_ (typeCheckClBlock class_name (Ident "")) clblocks
typeCheckTopDef (TDefCl _ (ClDefIn _ class_name parent_name clblocks)) = do
  mapM_ (typeCheckClBlock class_name parent_name) clblocks

typeCheckClBlock :: Ident -> Ident -> ClBlock -> Result ()
typeCheckClBlock class_name@(Ident cl_name) parent_name 
                          (ClBFn p fun@(FnDef pos type_ ident args block)) = do
  env <- ask
  when (parent_name /= Ident "") $ do
    unless (Map.member parent_name (classEnv env)) $
      throwE $ "Class " ++ showIdent class_name ++ " at " ++ showPackedPos pos
                ++ " has an undeclared parent class " ++ showIdent parent_name
    funParentType <- ifIdentIsIntClassOrAncestors pos parent_name ident
    case funParentType of
      Just t -> do
        let argTypes = map (\(Arg _ type_ _) -> type_) args
            funType = Fun pos type_ argTypes
        unless (eqType funType t) $
          throwE $ "Function " ++ showIdent ident ++ " at " ++ showPackedPos pos
                    ++ " has a different type than the parent class"
      Nothing -> return ()
  -- add the class elements to the environment
  case Map.lookup class_name (classEnv env) of
    Just (ClassE classElements parent) -> do
      let classElementsWithoutFunctions = Map.filter (\x -> case x of
            Fun {} -> False
            _ -> True) classElements
      let newVarTypes = Map.union classElementsWithoutFunctions (head (varTypes env))
      let combinedEnv = env { varTypes =
        [Map.union (Map.singleton (Ident "self") (Class p class_name)) newVarTypes]}
      local (const combinedEnv) $ 
        typeCheckTopDef (TDefFun p (FnDef pos type_ ident args block))
    Nothing -> throwE $ "Undeclared class1 " ++ showIdent class_name ++ " at "
                          ++ showPackedPos pos
typeCheckClBlock class_name@(Ident cl_name) parent_name 
  (ClBFn p fun@(FnDefNoR pos ident args block)) =
  typeCheckClBlock class_name parent_name 
    (ClBFn p (FnDef pos (Void pos) ident args block))
typeCheckClBlock class_name parent_name (ClBDec pos arg) = do
  let (ident, type_) = case arg of
                Arg p t i -> (i, t)
  when (parent_name /= Ident "") $ do
    parent_type <- ifIdentIsIntClassOrAncestors pos parent_name ident
    unless (isNothing parent_type) $
      throwE $ "Variable " ++ showIdent ident ++ " at " ++ showPackedPos pos
              ++ " is already declared in the parent class"
  checkIfCorrectType type_


checkIfCorrectType :: Type -> Result ()
checkIfCorrectType (Class pos ident) = do
  env <- asks classEnv
  case Map.lookup ident env of
    Just _ -> return ()
    Nothing -> throwE $ "Undeclared class2 " ++ showIdent ident ++ " at "
                          ++ showPackedPos pos
checkIfCorrectType _ = return ()

typeCheckBlock :: Block -> Result Env
typeCheckBlock (Block pos stmts) = do
  env <- ask
  -- Add a new environment for the block
  -- If there is only global environment, add a local for that block
  let newEnv = if length (varTypes env) == 2
                then env
                else env { varTypes = Map.empty : varTypes env }
  -- Type check each statement in the block
  foldM (\env' stmt -> do
            local (const env') (typeCheckStmt stmt)
        ) newEnv stmts

typeCheckStmt :: Stmt -> Result Env
typeCheckStmt x = case x of
  Empty _ -> ask
  BStmt _ block -> do
    env <- ask
    varTypesList <- asks varTypes
    -- if we calling another block inside a block
    -- we need to merge the local variables of the block with the global
    let (vt1, vt2) = case varTypesList of
                        [v1, v2] -> (v1, v2)
    let env' = env { varTypes = [Map.union vt1 vt2] }
    env'' <- local (const env') $ typeCheckBlock block
    return env {returned = returned env''}
  Decl _ type_ items -> do
    -- if we declare we add a variables to the current block environment
    env <- ask
    let currVarTypes = head (varTypes env)
    let outerVarTypes = tail (varTypes env)
    newVarTypes <- foldM
      (\currVarTypes' item -> typeCheckItem item type_ currVarTypes')
        currVarTypes items
    return env { varTypes = newVarTypes : outerVarTypes }
  Ass pos ident expr -> do
    env <- asks varTypes
    type_ <- typeCheckExpr expr
    case lookupVar ident env of
      Just expectedType -> do
        eq2 <- eqType2 expectedType type_
        if eq2
          then ask
          else throwE $ "Type mismatch in assignment at " ++ showPackedPos pos
                          ++ ": expected " ++ showType expectedType
                          ++ ", but got " ++ showType type_
      Nothing -> throwE $ "Undeclared variable " ++ showIdent ident ++ " at "
                            ++ showPackedPos pos
  AAss pos ident expr1 expr2 -> do
    env <- asks varTypes
    type1_ <- typeCheckExpr expr1
    type2_ <- typeCheckExpr expr2
    if eqType type1_ (Int Nothing)
      then
        case lookupVar ident env of
          Just (Array _ expectedType) -> do
            eq2 <- eqType2 expectedType type2_
            if eq2
              then ask
              else throwE $ "Type mismatch in array assignment at " ++ showPackedPos pos
                              ++ ": expected " ++ showType expectedType
                              ++ ", but got " ++ showType type2_
          Just type_ -> throwE $ showIdent ident ++ " at " ++ showPackedPos pos
                          ++ " is not an array, but a " ++ showType type_
          Nothing -> throwE $ "Undeclared variable " ++ showIdent ident ++ " at "
                                ++ showPackedPos pos
      else throwE $ "Type mismatch in access to array index at " ++ showPackedPos pos
                    ++ ": expected Int, but got " ++ showType type1_
  Incr pos ident -> do
    env <- asks varTypes
    case lookupVar ident env of
      Just (Int _) -> do
        ask
      Just type_ -> do
        throwE $ showIdent ident ++ " at " ++ showPackedPos pos
                  ++ " is not an integer, but a " ++ showType type_
      Nothing -> do
        throwE $ "Undeclared variable " ++ showIdent ident ++ " at "
                  ++ showPackedPos pos
  AIncr pos ident expr -> typeCheckStmt $ AAss pos ident expr (ELitInt pos 0)
  Decr pos ident -> typeCheckStmt $ Incr pos ident
  ADecr pos ident expr -> typeCheckStmt $ AAss pos ident expr (ELitInt pos 0)
  Ret pos expr -> do
    type_ <- typeCheckExpr expr
    expectedType <- asks returnType
    eq2 <- eqType2 expectedType type_
    if eq2
      then do
        if not (eqType expectedType (Void Nothing))
          then do
            env <- ask
            return env { returned = True }
          else
            throwE $ "Void function returs something at " ++ showPackedPos pos
      else throwE $ "Type mismatch in return at " ++ showPackedPos pos
                    ++ ": expected " ++ showType expectedType
                    ++ ", but got " ++ showType type_
  VRet pos -> do
    expectedType <- asks returnType
    if eqType expectedType (Void Nothing)
      then do
        env <- ask
        return env { returned = True }
      else throwE $ "Type mismatch in return at " ++ showPackedPos pos
                      ++ ": expected " ++ showType expectedType
                      ++ ", but got Void"
  Cond pos expr stmt -> do
    type_ <- typeCheckExpr expr
    if eqType type_ (Bool Nothing)
      then do
        res <- interpretBool expr
        env' <- typeCheckStmt stmt
        -- if we 100% sure that the condition is true
        -- then we now than function has a return statement
        if res == Just True && returned env'
          then do
            env <- ask
            return env { returned = True }
        else ask
      else throwE $ "Type mismatch in condition at "
                      ++ showPackedPos (hasPosition expr)
                      ++ ": expected Bool, but got " ++ showType type_
  CondElse pos expr stmt1 stmt2 -> do
    type_ <- typeCheckExpr expr
    if eqType type_ (Bool Nothing)
      then do
        env <- ask
        env1 <- typeCheckStmt stmt1
        env2 <- typeCheckStmt stmt2
        res <- interpretBool expr
        -- the return logic is the same as in the Cond
        -- but we have more cases to check
        case res of
          Just True -> do
            if not (returned env1)
              then ask
            else do
              return env { returned = True }
          Just False -> do
            if not (returned env2)
              then ask
            else do
              return env { returned = True }
          Nothing -> do
            if not (returned env1) || not (returned env2)
              then ask
            else do
              return env { returned = True }
      else throwE $ "Type mismatch in condition at "
                    ++ showPackedPos (hasPosition expr)
                    ++ ": expected Bool, but got " ++ showType type_
  While _ expr stmt -> do
    type_ <- typeCheckExpr expr
    if eqType type_ (Bool Nothing)
      then do
        env' <- typeCheckStmt stmt
        res <- interpretBool expr
        if res == Just True
          then do
            env <- ask
            -- We accept infinite loops with no return statement
            return env { returned = True }
        else ask
      else throwE $ "Type mismatch in while condition at "
            ++ showPackedPos (hasPosition expr) ++ ": expected Bool, but got "
              ++ showType type_
  ForEach pos type_ val arr stmt -> do
    varTypesList <- asks varTypes
    let (v1, v2) = case varTypesList of
                      [v1', v2'] -> (v1', v2')
    env <- ask
    varEnv <- asks varTypes
    case lookupVar arr varEnv of
      Just (Array _ type1_) -> do
        eq2 <- eqType2 type_ type1_
        unless eq2 $ do
          throwE $ "Type mismatch in for each at " ++ showPackedPos pos
                    ++ ": expected " ++ showType type_ ++ ", but got "
                    ++ showType type1_
        -- we create a new environment for the for with the variable declared
        -- in the for loop
        local (const env { varTypes = Map.singleton val type1_ : [Map.union v1 v2] })
          $ do
            _ <- typeCheckStmt stmt
            return env
      Just type_ -> throwE $ showIdent arr ++ " at " ++ showPackedPos pos
                      ++ " is not an array, but a " ++ showType type_
      Nothing -> throwE $ "Undeclared array " ++ showIdent arr ++ " at "
                          ++ showPackedPos pos
  SExp _ expr -> do
    _ <- typeCheckExpr expr
    ask
-- Classes
  CVAss pos cl_ident ident expr -> do
    class_type <- typeCheckExpr (EVar pos cl_ident)
    let cl_type = case class_type of
                    Class _ ident -> ident
    type_ <- ifIdentIsIntClassOrAncestors pos cl_type ident
    case type_ of
      Just t -> do
        type2 <- typeCheckExpr expr
        eq2 <- eqType2 t type2
        if eq2
          then ask
          else throwE $ "Type mismatch in class variable assignment at " ++ showPackedPos pos
                        ++ ": expected " ++ showType t ++ ", but got " ++ showType type2
      Nothing -> throwE $ "Class " ++ showIdent cl_ident ++
                         " does not have a variable " ++ showIdent ident
                         ++ " at " ++ showPackedPos pos

typeCheckItem :: Item -> Type -> VarEnv -> Result VarEnv
typeCheckItem (NoInit pos ident) type_ varEnv = do
  if Map.member ident varEnv
    then throwE $ "Variable " ++ showIdent ident ++ " at " ++ showPackedPos pos
                    ++ " is already declared in this scope" ++ " at "
                    ++ case Map.lookup ident varEnv of
                         Just t -> showPackedPos (hasPosition t)
    else do
      checkIfCorrectType type_
      return $ Map.insert ident type_ varEnv
typeCheckItem (Init pos ident expr) type_ varEnv = do
  type_' <- typeCheckExpr expr
  eq2 <- eqType2 type_ type_'
  if eq2
    then typeCheckItem (NoInit pos ident) type_ varEnv
    else throwE $ "Type mismatch in initialization at " ++ showPackedPos pos
                  ++ ": expected " ++ showType type_ ++ ", but got " ++ showType type_'

typeCheckExpr :: Expr -> Result Type
typeCheckExpr x = case x of
  EVar pos ident -> do
    env <- asks varTypes
    case lookupVar ident env of
      Just type_ -> return type_
      Nothing -> throwE $ "Undeclared variable " ++ showIdent ident ++ " at "
                          ++ showPackedPos pos
  ELitInt pos i ->
    -- check if init is bigger than 7 bytes
    if i > 2^31 - 1 || i < - (2 ^ 31)
      then throwE $ "Integer literal " ++ show i ++ " at " ++ showPackedPos pos
                    ++ " is too big"
      else return $ Int pos
  ELitTrue pos -> return $ Bool pos
  ELitFalse pos -> return $ Bool pos
  EApp pos ident exprs -> do
    env <- ask
    types <- mapM typeCheckExpr exprs
    case lookupVar ident (varTypes env) of
      Just (Fun _ returnType_ argTypes) -> do
        let bb = length argTypes == length types
        eqs2 <- (if bb then (do
          eqs2 <- zipWithM eqType2 argTypes types
          return $ and eqs2) else (do return False))
        if bb && eqs2
          then return returnType_
          else throwE $ "Type mismatch in function call at " ++ showPackedPos pos
                          ++ ": expected " ++ show (map showType argTypes)
                          ++ ", but got "  ++ show (map showType types)
      Just type_ -> throwE $ showIdent ident ++ " at " ++ showPackedPos pos
                          ++ " is not a function, but a " ++ showType type_
      Nothing -> throwE $ "Undeclared function " ++ showIdent ident ++ " at "
                          ++ showPackedPos pos
  EString pos _ -> return $ Str pos
  AIndex pos ident expr2 -> do
    env <- asks varTypes
    case lookupVar ident env of
      Just (Array _ type_) -> do
        type2 <- typeCheckExpr expr2
        if eqType type2 (Int Nothing)
          then return type_
          else throwE $ "Type mismatch in array index at " ++ showPackedPos pos
                        ++ ": expected Int, but got " ++ showType type2
      Just type_ -> throwE $ showIdent ident ++ " at " ++ showPackedPos pos
                      ++ " is not an array, but a " ++ showType type_
      Nothing -> throwE $ "Undeclared array " ++ showIdent ident ++ " at "
                          ++ showPackedPos pos
  NewArray pos type_ expr -> do
    type_' <- typeCheckExpr expr
    if eqType type_' (Int Nothing)
      then return $ Array pos type_
      else throwE $ "Type mismatch in new array at " ++ showPackedPos pos
                    ++ ": expected Int, but got " ++ showType type_'
  Neg pos expr -> do
    type_ <- typeCheckExpr expr
    if eqType type_ (Int Nothing)
      then return type_
      else throwE $ "Type mismatch in negation at " ++ showPackedPos pos
                    ++ ": expected Int, but got " ++ showType type_
  Not pos expr -> do
    type_ <- typeCheckExpr expr
    if eqType type_ (Bool Nothing)
      then return type_
      else throwE $ "Type mismatch in negation at " ++ showPackedPos pos
                    ++ ": expected Bool, but got " ++ showType type_
  EMul pos expr1 _ expr2 -> do
    type1 <- typeCheckExpr expr1
    type2 <- typeCheckExpr expr2
    if eqType type1 (Int Nothing) && eqType type2 (Int Nothing)
      then return $ Int pos
      else throwE $ "Type mismatch in multiplication at " ++ showPackedPos pos
                    ++ ": expected Int, but got " ++ showType type1 ++ " and "
                    ++ showType type2
  EAdd pos expr1 addOp expr2 -> do
    case addOp of
      Plus _ -> do
        type1 <- typeCheckExpr expr1
        type2 <- typeCheckExpr expr2
        if eqType type1 (Int Nothing) && eqType type2 (Int Nothing)
          then return $ Int pos
        else if eqType type1 (Str Nothing) && eqType type2 (Str Nothing)
          then return $ Str pos
        else throwE $ "Type mismatch in addition at " ++ showPackedPos pos
                      ++ ": expected both Int or both Str, but got "
                      ++ showType type1 ++ " and " ++ showType type2
      Minus _ -> do
        type1 <- typeCheckExpr expr1
        type2 <- typeCheckExpr expr2
        if eqType type1 (Int Nothing) && eqType type2 (Int Nothing)
          then return $ Int pos
        else throwE $ "Type mismatch in subtraction at " ++ showPackedPos pos
                      ++ ": expected both Int, but got " ++ showType type1
                      ++ " and " ++ showType type2
  ERel pos expr1 relOp expr2 -> do
    case relOp of
      EQU _ -> do
        typeCheckExpr (ERel pos expr1 (NE pos) expr2)
      NE _ -> do
        type1 <- typeCheckExpr expr1
        type2 <- typeCheckExpr expr2
        eq2 <- eqType2 type1 type2
        eq22 <- eqType2 type2 type1
        if eq2 || eq22
          then return $ Bool pos
        else throwE $ "Type mismatch in relation at " ++ showPackedPos pos
                      ++ ": expected both the same type, but got "
                      ++ showType type1 ++ " and "
                      ++ showType type2
      _ -> do
        type1 <- typeCheckExpr expr1
        type2 <- typeCheckExpr expr2
        if eqType type1 (Int Nothing) && eqType type2 (Int Nothing)
          then return $ Bool pos
        else throwE $ "Type mismatch in relation at " ++ showPackedPos pos
                      ++ ": expected both Int, but got " ++ showType type1
                      ++ " and " ++ showType type2

  EAnd pos expr1 expr2 -> do
    type1 <- typeCheckExpr expr1
    type2 <- typeCheckExpr expr2
    if eqType type1 (Bool Nothing) && eqType type2 (Bool Nothing)
      then return $ Bool pos
      else throwE $ "Type mismatch in conjunction at " ++ showPackedPos pos
                    ++ ": expected Bool, but got " ++ showType type1 ++ " and "
                    ++ showType type2
  EOr pos expr1 expr2 -> do
    type1 <- typeCheckExpr expr1
    type2 <- typeCheckExpr expr2
    if eqType type1 (Bool Nothing) && eqType type2 (Bool Nothing)
      then return $ Bool pos
      else throwE $ "Type mismatch in disjunction at " ++ showPackedPos pos
                    ++ ": expected Bool, but got " ++ showType type1 ++ " and "
                    ++ showType type2
-- TODO: Classes
  ECNew pos ident -> do
    return $ Class pos ident
  ECApp pos cl_ident fun_ident exprs -> do
    class_type <- typeCheckExpr (EVar pos cl_ident)
    cl_type <- case class_type of
                    Class _ ident -> return ident
                    type_ -> throwE $ "Variable " ++ showIdent cl_ident ++ " at "
                              ++ showPackedPos pos ++ " is not a class, but a "
                              ++ showType type_
    type_ <- ifIdentIsIntClassOrAncestors pos cl_type fun_ident
    case type_ of
      Just (Fun _ returnType argTypes) -> do
        types <- mapM typeCheckExpr exprs
        let bb = length argTypes == length types
        eq2 <- (if bb then (do
          eqs2 <- zipWithM eqType2 argTypes types
          return $ and eqs2) else (do return False))
        if bb && eq2
          then return returnType
          else throwE $ "Type mismatch in class function call at " ++ showPackedPos pos
                          ++ ": expected " ++ show (map showType argTypes)
                          ++ ", but got "  ++ show (map showType types)
      Just type_ -> throwE $ showIdent fun_ident ++ " at " ++ showPackedPos pos
                          ++ " is not a function, but a " ++ showType type_
      Nothing -> throwE $ "Class " ++ showIdent cl_ident ++
                         " does not have a function " ++ showIdent fun_ident
                         ++ " at " ++ showPackedPos pos
  ECVar pos cl_ident ident -> do
    class_type <- typeCheckExpr (EVar pos cl_ident)
    case class_type of
      Class _ ci -> do
        type_ <- ifIdentIsIntClassOrAncestors pos ci ident
        case type_ of
          Just t -> return t
          Nothing -> throwE $ "Class " ++ showIdent cl_ident ++
                         " does not have a variable " ++ showIdent ident
                         ++ " at " ++ showPackedPos pos
      Array _ _ -> if ident == Ident "length" then return $ Int pos
                          else throwE $ "Array does not have a variable "
                              ++ showIdent ident ++ " at " ++ showPackedPos pos
      type_ -> throwE $ "Variable " ++ showIdent ident ++ " at " ++ showPackedPos pos
                      ++ " is not a class or an array, but a " ++ showType type_
  ECNull pos ident -> do
    return $ Class pos ident

-- Local function to interpret some subset of if argumnets that are boolean
-- its used to check if the condition is always true or always false
-- if the Expr is too complicated (e.g. contains function calls or variables) 
-- it returns Nothing
interpretBool :: Expr -> Result (Maybe Bool)
interpretBool (ELitTrue _) =  return $ Just True
interpretBool (ELitFalse _) = return $ Just False
interpretBool (Not _ expr) = do
  res <- interpretBool expr
  case res of
    Just True -> return $ Just False
    Just False -> return $ Just True
    Nothing -> return Nothing
interpretBool (ERel _ expr1 relOp expr2) = do
  res1 <- interpretBool expr1
  res2 <- interpretBool expr2
  case (res1, res2) of
    (Just x, Just y) -> case relOp of
      EQU _ -> return $ Just $ x == y
      NE _ -> return $ Just $ x /= y
      _ -> return Nothing
    _ -> return Nothing
interpretBool (EAnd _ expr1 expr2) = do
  res1 <- interpretBool expr1
  res2 <- interpretBool expr2
  case (res1, res2) of
    (Just x, Just y) -> return $ Just $ x && y
    _ -> return Nothing
interpretBool (EOr _ expr1 expr2) = do
  res1 <- interpretBool expr1
  res2 <- interpretBool expr2
  case (res1, res2) of
    (Just x, Just y) -> return $ Just $ x || y
    _ -> return Nothing
interpretBool _ = return Nothing


lookupVar :: Ident -> [Map.Map Ident Type] -> Maybe Type
lookupVar ident [] = Nothing
lookupVar ident (env:envs) = case Map.lookup ident env of
  Just t -> Just t
  Nothing -> lookupVar ident envs

-- Local comparison function for Type' a
-- It is used to compare types in the type checker
-- It discardes the position information
eqType :: Type' a -> Type' a -> Bool
eqType (Int _) (Int _) = True
eqType (Str _) (Str _) = True
eqType (Bool _) (Bool _) = True
eqType (Void _) (Void _) = True
eqType (Array _ t1) (Array _ t2) = eqType t1 t2
eqType (Fun _ retType1 argTypes1) (Fun _ retType2 argTypes2) =
  eqType retType1 retType2 && length argTypes1 == length argTypes2
    && and (zipWith eqType argTypes1 argTypes2)
eqType (Class _ ident1) (Class _ ident2) = ident1 == ident2
eqType _ _ = False

eqType2 :: Type -> Type -> Result Bool
eqType2 (Class pos1 ident1) (Class pos2 ident2) = do
  if ident1 == ident2
    then return True
  else do
    ifClassIsAncestor ident2 ident1
eqType2 t1 t2 = return $ eqType t1 t2

-- Local show function for Type' a
showType :: Type' a -> String
showType (Int _) = "Int"
showType (Str _) = "Str"
showType (Bool _) = "Bool"
showType (Void _) = "Void"
showType (Array _ t) = "Array(" ++ showType t ++ ")"
showType (Fun _ retType argTypes) =
  showType retType ++ "(" ++ unwords (map showType argTypes) ++ ")"
showType (Class _ ident) = "Class(" ++ showIdent ident ++ ")"

-- local function to show line and column
showTypePos :: (Int, Int) -> String
showTypePos (l, c) = "line " ++ show l ++ ", column " ++ show c

-- local function to show pacek position
showPackedPos :: Maybe (Int, Int) -> String
showPackedPos Nothing = "unknown position"
showPackedPos (Just pos) = showTypePos pos

-- local function to show ident
showIdent :: Ident -> String
showIdent (Ident s) = show s

