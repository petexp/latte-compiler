{-# OPTIONS_GHC -fno-warn-unused-matches #-}
{-# LANGUAGE LambdaCase #-}

module GenerateEspresso where

import Prelude
import AbsLatte
import AbsEspresso
import Control.Monad.State
import Control.Monad.Reader
import Control.Monad.Except
import qualified Data.Map as Map
import Data.Bits (Bits(bit))
import Distribution.Compat.CharParsing (CharParsing(string))
import qualified Data.Set as Set
import Distribution.Compat.Lens (set)
import Data.List ( sortBy, foldl', findIndex )
import Data.Function (on)
import Data.Maybe

type CodeGen a = ExceptT String (ReaderT Env (State CodeGenState)) a
type Location = String
data Class = Class
  { clsFields :: [(AbsEspresso.Type, String)],
    parent :: String
  }

-- the local variables environment 
data Env = Env
  {
    varEnv :: Map.Map String (AbsEspresso.Type, Location)
  , returnLabel :: Label
  , returnVar :: Maybe String
  }

data Terminator = JUMP Label | CJUMP Label Label | RET | NONE deriving (Eq)
data BasicBlock = BasicBlock
  {
    label :: String
  , instrs :: [Instr]
  , terminator :: Terminator
  , outNodes :: [Label]
  }

data CodeGenState = CodeGenState
  {
    nextTemp :: Int -- next temporary variable number
  , nextLabel :: Int -- next label number
  , code :: Map.Map Int BasicBlock -- the corrent order of blocks in the program
  , labelsToBlocks :: Map.Map Label Int -- for future CFG conclsion
  , funs :: Map.Map FunName FunDef -- function definitions
  , globalStrings :: Map.Map String Val
  , globalClasses :: Map.Map String GenerateEspresso.Class
  , currentBlock :: Int -- the current block number
  , defs :: Map.Map String (Set.Set Label) -- the set of blocks  where the
                                           -- variable is defined (for CFG)
  , varTypes :: Map.Map String AbsEspresso.Type -- the type of the variable
                                                -- for phi insertion (for CFG)
  , blockVariables :: Map.Map Int (Set.Set String) -- the set of variables
                                                           -- used in the block
  }

data FunDef = FunDef
  {
    fun_return :: AbsEspresso.Type
  , fun_args :: [AbsEspresso.Type]
  , fun_start :: Int -- the first block of the function
  , fun_end :: Int -- the last block of the function
  }

initialState :: CodeGenState
initialState = CodeGenState
  { nextTemp = 0
  , nextLabel = 0
  , code = Map.empty
  , labelsToBlocks = Map.empty
  , funs = Map.fromList
      [ ("printInt", FunDef TVoid [TInt] (-1) (-1))
      , ("printString", FunDef TVoid [TString] (-1) (-1))
      , ("error", FunDef TVoid [] (-1) (-1))
      , ("readInt", FunDef TInt [] (-1) (-1))
      , ("readString", FunDef TString [] (-1) (-1))
      , ("concatenate_string", FunDef TString
                                      [TString, TString] (-1) (-1))
      , ("malloc", FunDef (TLoc TByte) [TInt] (-1) (-1))
      , ("memset", FunDef (TLoc TByte) [TLoc TByte, TInt, TInt] (-1) (-1))
      ]
  , globalStrings = Map.empty
  , globalClasses = Map.empty
  , currentBlock = 0
  , defs = Map.empty
  , varTypes = Map.empty
  , blockVariables = Map.empty
  }

runCodeGen :: Env -> CodeGenState -> CodeGen a -> (Either String a, CodeGenState)
runCodeGen env st m = runState (runReaderT (runExceptT m) env) st

-- a function to emit Espresso inclsions
-- it adds the inclsion to the current block
-- it create a new block if inclsion is new label
-- it updating a block terminator if inclsion is a terminator
-- it does add a code to the cuurent block if the block has already terminated
emit :: Instr -> CodeGen ()
emit instr@(Ilabel l) = do
  s <- get
  -- create a new block and add it to the state
  let blockIndex = currentBlock s + 1
  let newBlock = BasicBlock l [instr] NONE []
  put s { currentBlock = blockIndex,
          code = Map.insert blockIndex newBlock (code s) ,
          labelsToBlocks = Map.insert l blockIndex (labelsToBlocks s) }
emit instr@(Iret typ val) = do
  env <- ask
  case returnLabel env of
    "" -> do
        s <- get
        -- if the current block has already terminated, do nothing
        let blockIndex = currentBlock s
        let block = code s Map.! blockIndex
        if terminator block /= NONE
          then return ()
          else do
            -- add Espresso inclsion to the current block
            let updatedBlock = block { instrs = instrs block ++ [instr], terminator = RET }
            put s { code = Map.insert blockIndex updatedBlock (code s) }
            modify $ \s -> s { code = Map.adjust
                (\b -> b { terminator = RET }) blockIndex (code s) }
    _ -> do
      case returnVar env of
        Just retunr_name -> do
          setLocal retunr_name val
          emit $ Ijmp (returnLabel env)
        Nothing -> do
          emit $ Ijmp (returnLabel env)
emit instr = do
  s <- get
  -- if the current block has already terminated, do nothing
  let blockIndex = currentBlock s
  let block = code s Map.! blockIndex
  if terminator block /= NONE
    then return ()
    else do
      -- add Espresso inclsion to the current block
      let updatedBlock = block { instrs = instrs block ++ [instr] }
      put s { code = Map.insert blockIndex updatedBlock (code s) }
      case instr of
        -- if the inclsion is a terminator, update the block terminator
        Ijmp l -> modify $ \s -> s
          { code = Map.adjust
                (\b -> b { terminator = JUMP l, outNodes = outNodes b ++ [l] })
                                                          blockIndex (code s) }
        Ibr _ ltrue lfalse -> modify $ \s -> s
          { code = Map.adjust
            (\b -> b { terminator =
                CJUMP ltrue lfalse, outNodes = outNodes b ++ [ltrue, lfalse] })
                                                           blockIndex (code s) }
        Icall _ _ (VGlobal name) _ -> do
        -- if the inclsion is a call, update the call number
        -- this is only useful to predefined inclsions
        -- if the predefined inclsion was called GenerateLLVM will add a declare
        -- inclsion to the beginning of the program
          case Map.lookup name (funs s) of
            Just (FunDef _ _ fstart fend) -> do
             when (fend == -1) $ modify $ \s -> s
              { funs = Map.insert name (funs s Map.! name) { fun_start = fstart + 1 } (funs s) }
        _ -> return ()

hasTerminated :: CodeGen Bool
hasTerminated = do
  s <- get
  let blockIndex = currentBlock s
  let block = code s Map.! blockIndex
  return $ terminator block /= NONE

freshTemp :: String -> CodeGen String
freshTemp name = do
  s <- get
  let r = nextTemp s
  put s { nextTemp = r + 1 }
  return (name ++ "_" ++ show r)

freshLabel :: String -> CodeGen String
freshLabel name = do
  s <- get
  let l = nextLabel s
  put s { nextLabel = l + 1 }
  return ("L" ++ "_" ++ name ++ "_" ++ show l)

getLocal :: String -> CodeGen (AbsEspresso.Type, Val)
getLocal name = do
  has_terminated <- hasTerminated
  if has_terminated then return (TInt, VConst 0)
  else do
    env <- asks varEnv
    case Map.lookup name env of
      Just (typ, loc) -> do
        -- add the variable to variables used in the current block
        modify $ \s -> s { blockVariables = Map.insertWith
          Set.union (currentBlock s) (Set.singleton loc) (blockVariables s) }
        return (typ, VLocal loc)
      Nothing -> error $ "Variable " ++ name ++ " not found in varEnv"

setLocal :: String -> Val -> CodeGen ()
setLocal name val = do
  has_terminated <- hasTerminated
  if has_terminated then return ()
  else do
    env <- asks varEnv
    case Map.lookup name env of
      Just (typ, loc) -> do
        -- if the variable is set, then add current block to the set of blocks
        -- where the variable is defined
        modify $ \s -> s { defs = Map.insertWith Set.union loc
                          (Set.singleton (label (code s Map.! currentBlock s)))
                                                                      (defs s) }
        modify $ \s -> s { blockVariables = Map.insertWith
          Set.union (currentBlock s) (Set.singleton loc) (blockVariables s) }
        -- set the variable to the new value
        emit $ Iassing loc typ val

-- function to return a pointer to global string 
-- if the string is not defined yet, it will be added to the global strings
-- and the pointer to the string will be returned
addGlobalString :: String -> CodeGen Val
addGlobalString str = do
  s <- get
  case Map.lookup str (globalStrings s) of
    Just val -> do
      bitcastedPtr <- freshTemp "tmp"
      emit $ Ibitcast bitcastedPtr (TLoc $ TArray TByte (length str + 1)) val
                                                                    TString
      return (VLocal bitcastedPtr)
    Nothing -> do
      let globalVar = VGlobal $ ".str" ++ show (Map.size (globalStrings s))
      put s { globalStrings = Map.insert str globalVar (globalStrings s) }
      bitcastedPtr <- freshTemp "tmp"
      emit $ Ibitcast bitcastedPtr (TLoc $ TArray TByte (length str + 1))
                                                          globalVar TString
      return (VLocal bitcastedPtr)

addArrayClass :: AbsEspresso.Type -> CodeGen ()
addArrayClass typ = do
  let name = showType typ
      t = case typ of
            (TAclass t) -> t
  let fields = [(TInt, "length"), (TLoc t, "array")]
  s <- get
  case Map.lookup name (globalClasses s) of
    Just _ -> return ()
    Nothing -> do
      let cls = GenerateEspresso.Class { clsFields = fields, parent = "" }
      put s { globalClasses = Map.insert name cls (globalClasses s) }

allocateClass :: String -> CodeGen (AbsEspresso.Type, Val)
allocateClass name = do
  s <- get
  case Map.lookup name (globalClasses s) of
    Just cls -> do
      let fields = clsFields cls
          cls_size = sum $ map (elemSize . fst) fields
      -- Allocate memory for the cls and return a pointer to the cls
      cls_ptr <- freshTemp "tmp"
      emit $ Icall cls_ptr (TLoc TByte) (VGlobal "malloc") [(TInt, VConst cls_size)]
      useless <- freshTemp "tmp"
      emit $ Icall useless (TLoc TByte) (VGlobal "memset")
        [(TLoc TByte, VLocal cls_ptr), (TInt, VConst 0), (TInt, VConst cls_size)]
      -- Store the pointers to the functions in the class
      mapM_ (setFunctionPointer name cls_ptr) fields
      return (TClassDummy name, VLocal cls_ptr)
    Nothing -> error $ "Class " ++ name ++ " not found in globalClasses"

setFunctionPointer :: String ->  String -> (AbsEspresso.Type, String) -> CodeGen ()
setFunctionPointer className cls_ptr (fieldType, fieldName) = do
  case fieldType of
    TFunction retType argTypes -> do
      funcName <- findFunction fieldName className
      case funcName of
        Just fn -> do
          let funcPtr = VGlobal fn
          setClassField (TClassDummy className, VLocal cls_ptr) fieldName funcPtr
        Nothing -> error $ "Function " ++ fieldName ++ " not found in class " 
                      ++ className ++ " or its ancestors"
    _ -> return ()

findFunction :: String -> String -> CodeGen (Maybe String)
findFunction funcName className = do
  s <- get
  let name = className ++ "_" ++ funcName
  case Map.lookup name (funs s) of
    Just _ -> return $ Just name
    Nothing -> case Map.lookup className (globalClasses s) of
      Just cls -> if parent cls == ""
                  then return Nothing
                  else findFunction funcName (parent cls)
      Nothing -> return Nothing

-- Function to get a cls field
getClassField :: (AbsEspresso.Type, Val) -> String -> CodeGen (AbsEspresso.Type, Val)
getClassField val field_name = do
  (field_type, field_ptr) <- getFieldPointer val field_name
  case field_type of
    (TLoc typ) -> do
      element <- freshTemp "tmp"
      emit $ Iload element typ field_ptr
      return (typ, VLocal element)

-- Function to set a cls field
setClassField :: (AbsEspresso.Type, Val) -> String -> Val -> CodeGen ()
setClassField cls_val field_name val = do
  (field_type, field_ptr) <- getFieldPointer cls_val field_name
  case field_type of
    (TLoc typ) -> emit $ Istore typ (getReg field_ptr) val

getFieldPointer :: (AbsEspresso.Type, Val) -> String -> CodeGen (AbsEspresso.Type, Val)
getFieldPointer (typ, cls_ptr) field_name = do
  s <- get
  case typ of
    TClassDummy name -> do
      case Map.lookup name (globalClasses s) of
        Just cls -> do
          let fields = clsFields cls
              field_index = fromMaybe (error $ "Field " ++ field_name ++ " not found in class " ++ name) $
                      findIndex (\(_, fname) -> fname == field_name) fields
              field_type = fst (fields !! field_index)
              offset = sum $ map (elemSize . fst) (take field_index fields)
          field_ptr <- freshTemp "tmp"
          emit $ Igetptr field_ptr TByte cls_ptr [(TInt, VConst offset)]
          bitcastedPtr <- freshTemp "tmp_cast"
          emit $ Ibitcast bitcastedPtr (TLoc TByte) (VLocal field_ptr) (TLoc field_type)
          return (TLoc field_type, VLocal bitcastedPtr)
        Nothing -> error $ "Class " ++ name ++ " not found in globalClasses"
    _ -> error "Expected TClassDummy type"

genCond :: Expr -> Label -> Label -> CodeGen ()
genCond (ERel _ e1 op e2) ltrue lfalse = do
    (typ, val1) <- genExpr e1
    (_, val2) <- genExpr e2
    temp <- freshTemp "tmp"
    emit $ Icmp (transRelOp op) temp typ val1 val2
    emit $ Ibr (VLocal temp) ltrue lfalse
genCond (EAnd _ e1 e2) ltrue lfalse = do
    lmid <- freshLabel "if-mid"
    genCond e1 lmid lfalse
    emit $ Ilabel lmid
    genCond e2 ltrue lfalse
genCond (EOr _ e1 e2) ltrue lfalse = do
    lmid <- freshLabel "if-mid"
    genCond e1 ltrue lmid
    emit $ Ilabel lmid
    genCond e2 ltrue lfalse
genCond (AbsLatte.Not _ e) ltrue lfalse = genCond e lfalse ltrue
genCond e ltrue lfalse = do
    (_, val) <- genExpr e
    emit $ Ibr val ltrue lfalse

genExpr :: Expr -> CodeGen (AbsEspresso.Type, Val)
genExpr (EVar _ (Ident s)) = getLocal s
genExpr (ELitInt _ i) = return (TInt, VConst (fromIntegral i))
genExpr (ELitTrue _) = return (TBool, VConst 1)
genExpr (ELitFalse _) = return (TBool, VConst 0)
genExpr (EApp _ (Ident f) es) = do
  vs <- mapM genExpr es
  r <- freshTemp "tmp"
  s <- get
  case Map.lookup f (funs s) of
    Just (FunDef rtype ts _ _) -> do
      emit $ Icall r rtype (VGlobal f) (zip ts (map snd vs))
      return (rtype, VLocal r)
genExpr (AbsLatte.Neg _ e) = do
  (typ, val) <- genExpr e
  temp <- freshTemp "tmp"
  emit $ Ibinop Sub temp typ (VConst 0) val
  return (typ, VLocal temp)
genExpr (AbsLatte.Not _ e) = do
  (typ, val) <- genExpr e
  temp <- freshTemp "tmp"
  emit $ Ibinop AbsEspresso.Xor temp typ val (VConst 1)
  return (typ, VLocal temp)
genExpr (EString _ str) = do
  val <- addGlobalString str
  return (TString, val)
genExpr (EMul _ e1 (Mod _) e2) = do
  (typ1, val1) <- genExpr e1
  (typ2, val2) <- genExpr e2
  temp <- freshTemp "tmp"
  emit $ Imod temp typ1 val1 val2
  return (typ1, VLocal temp)
genExpr (EMul _ e1 op e2) = genBinOp (mulOpToBinOp op) e1 e2
genExpr (EAdd _ e1 op e2) = genBinOp (addOpToBinOp op) e1 e2
genExpr (ERel _ e1 op e2) = do
  (typ1, val1) <- genExpr e1
  (_, val2) <- genExpr e2
  temp <- freshTemp "tmp"
  emit $ Icmp (transRelOp op) temp typ1 val1 val2
  return (TBool, VLocal temp)
genExpr e@(EAnd _ e1 e2) = genBoolExpr e
genExpr e@(EOr _ e1 e2) = genBoolExpr e
-- Arrays
genExpr (AIndex _ (Ident name) expr2) = do
  (atyp, loc) <- getLocal name
  (_, val) <- genExpr expr2
  elementptr <- freshTemp "tmp"
  (arr_type, ptr) <- getClassField (TClassDummy (showType atyp), loc) "array"
  let typ = case arr_type of
              (TLoc t) -> t
  emit $ Igetptr elementptr typ ptr [(TInt, val)]
  element <- freshTemp "tmp"
  emit $ Iload element typ (VLocal elementptr)
  return (typ, VLocal element)
genExpr (NewArray _ t expr) = do
  (_, size_val) <- genExpr expr
  let typ = transType t
      arr_type = TAclass typ
  array_size <- case size_val of
                  VConst n -> return $ VConst (n * elemSize typ)
                  _ -> do
                    temp <- freshTemp "tmp"
                    emit $ Ibinop Mul temp TInt size_val (VConst (elemSize typ))
                    return $ VLocal temp
  malloc_ptr <- freshTemp "tmp"
  emit $ Icall malloc_ptr (TLoc TByte) (VGlobal "malloc") [(TInt, array_size)]
  -- setting the values to 0
  useless <- freshTemp "tmp"
  emit $ Icall useless (TLoc TByte) (VGlobal "memset")
    [(TLoc TByte, VLocal malloc_ptr), (TInt, VConst 0), (TInt, array_size)]
  array_ptr <- freshTemp "tmp"
  emit $ Ibitcast array_ptr (TLoc TByte) (VLocal malloc_ptr) (TLoc typ)
  let name = showType arr_type
  addArrayClass arr_type
  cls@(_, val) <- allocateClass name
  setClassField cls "length" size_val
  setClassField cls "array" (VLocal array_ptr)
  return (arr_type, val)
-- Classes
genExpr (ECNew _ (Ident name)) =
  allocateClass name
genExpr (ECApp _ (Ident name) (Ident f) es) = do
  vs <- mapM genExpr es
  r <- freshTemp "tmp"
  s <- get
  this <- getLocal name
  (f_type, f_ptr) <- getClassField this f
  case f_type of
    (TFunction rtype ts) -> do
      emit $ Icall r rtype f_ptr (zip ts (map snd (this:vs)))
      return (rtype, VLocal r)
genExpr (ECVar _ (Ident name) (Ident f)) = do
  this@(typ, loc) <- getLocal name
  case typ of
    (TClassDummy _) -> do
      getClassField this f
    (TAclass _) -> do
      getClassField (TClassDummy (showType typ), loc) "length"
genExpr (ECNull _ (Ident name)) = do
  tmp <- freshTemp "tmp"
  emit $ Iinttoptr tmp TInt (VConst 0) (TClassDummy name)
  return (TClassDummy name, VLocal tmp)

-- if a expresiion is a boolean expression, then it will be translated to a
-- condition this is necessery for lasy evaluation of boolean expressions
genBoolExpr :: Expr -> CodeGen (AbsEspresso.Type, Val)
genBoolExpr e = do
  ltrue <- freshLabel "if-true"
  lfalse <- freshLabel "if-false"
  lend <- freshLabel "if-end"
  genCond e ltrue lfalse
  emit $ Ilabel ltrue
  emit $ Ijmp lend
  emit $ Ilabel lfalse
  emit $ Ijmp lend
  emit $ Ilabel lend
  result <- freshTemp "tmp"
  emit $ Iphi result TBool [(VConst 1, ltrue), (VConst 0, lfalse)]
  return (TBool, VLocal result)

-- generate a binary operation expression
genBinOp :: BinOp -> Expr -> Expr -> CodeGen (AbsEspresso.Type, Val)
genBinOp op e1 e2 = do
  (typ1, val1) <- genExpr e1
  (typ2, val2) <- genExpr e2
  temp <- freshTemp "tmp"
  if typ1 == TString
    then do
      -- if the operation is concatenation of strings, then call the predefined
      -- function from liblary
      emit $ Icall temp TString (VGlobal "concatenate_string") [(TString, val1), (TString, val2)]
      return (TString, VLocal temp)
    else do
      emit $ Ibinop op temp typ1 val1 val2
      return (typ1, VLocal temp)

mulOpToBinOp :: MulOp -> BinOp
mulOpToBinOp (Times _) = Mul
mulOpToBinOp (AbsLatte.Div _) = AbsEspresso.Div

addOpToBinOp :: AddOp -> BinOp
addOpToBinOp (Plus _) = Add
addOpToBinOp (Minus _) = Sub

-- the main function to translate the program to Espresso
transProgram :: Program -> (Either String (), CodeGenState)
transProgram prog = runCodeGen env initialState $ do
  -- first add all function and class definitions to the state
  mapM_ addTopDef topdefs
  -- we need to update a class variables from parent classes to the child classes
  s <- get
  mapM_ (addAncestorsVals (globalClasses s)) (Map.keys (globalClasses s))
  -- then translate all top definitions
  mapM_ transTopDef topdefs
  where
    env = Env { varEnv = Map.empty, returnLabel = "", returnVar = Nothing }
    Program _ topdefs = prog

addTopDef :: TopDef -> CodeGen ()
addTopDef (TDefFun _ (FnDef _ t (Ident name) args _)) = do
  let funDef = FunDef (transType t) (map (\(Arg _ t _) -> transType t) args) (-1) (-1)
  modify $ \s -> s { funs = Map.insert name funDef (funs s) }
addTopDef (TDefFun _ (FnDefNoR _ (Ident name) args _)) = do
  let funDef = FunDef TVoid (map (\(Arg _ t _) -> transType t) args) (-1) (-1)
  modify $ \s -> s { funs = Map.insert name funDef (funs s) }
addTopDef (TDefCl _ (ClDef _ (Ident name) cl_blocks)) = do
  fields <- foldM (addClBlock name) [] cl_blocks
  let cls = GenerateEspresso.Class fields ""
  modify $ \s -> s { globalClasses = Map.insert name cls (globalClasses s) }
  return ()
addTopDef (TDefCl _ (ClDefIn _ (Ident name) (Ident parent) cl_blocks)) = do
  fields <- foldM (addClBlock name) [] cl_blocks
  let cls = GenerateEspresso.Class fields parent
  modify $ \s -> s { globalClasses = Map.insert name cls (globalClasses s) }
  return ()

addClBlock :: String -> [(AbsEspresso.Type, String)] -> ClBlock -> CodeGen [(AbsEspresso.Type, String)]
addClBlock class_name acc (ClBDec _ (Arg _ t (Ident name)))  = do
  return (acc ++ [(transType t, name)])
addClBlock class_name acc (ClBFn _ (FnDef pos t (Ident name) args block)) = do
  let new_arg = Arg Nothing (AbsLatte.Class Nothing (Ident class_name)) (Ident "thisClass")
  addTopDef (TDefFun pos (FnDef pos t (Ident (class_name ++ "_" ++ name))
    (new_arg:args) block))
  return (acc ++ [(TFunction (transType t)
           (map transArgType (new_arg:args))
          , name)]
         )
addClBlock class_name acc (ClBFn _ (FnDefNoR pos (Ident name) args block)) = do
  let new_arg = Arg Nothing (AbsLatte.Class Nothing (Ident class_name)) (Ident "thisClass")
  addTopDef (TDefFun pos (FnDefNoR pos (Ident (class_name ++ "_" ++ name))
    (new_arg:args) block))
  return (acc ++ [(TFunction TVoid
           (map transArgType (new_arg:args))
          , name)]
         )

addAncestorsVals :: Map.Map String GenerateEspresso.Class -> String -> CodeGen ()
addAncestorsVals old_classes name = do
  s <- get
  case Map.lookup name (globalClasses s) of
    Just cls -> do
      new_vals <- combineAncestorsVals old_classes name
      put s { globalClasses = Map.insert name
        (cls { clsFields = new_vals }) (globalClasses s) }

combineAncestorsVals :: Map.Map String GenerateEspresso.Class -> String -> CodeGen [(AbsEspresso.Type, String)]
combineAncestorsVals old_classes name = do
  case Map.lookup name old_classes of
    Just cls -> do
      let vals = clsFields cls
      case parent cls of
        "" -> return vals
        parent_name -> do
          parent_vals <- combineAncestorsVals old_classes parent_name
          let parent_names = map snd parent_vals
              filtered_vals = filter (\(_, fname) -> fname `notElem` parent_names) vals
          return $ parent_vals ++ filtered_vals

transTopDef :: TopDef -> CodeGen ()
transTopDef (TDefFun _ (FnDef _ t (Ident name) args block)) = do
  lentry <- freshLabel $ name ++ "-entry"
  returnLabel <- freshLabel $ name ++ "-end"
  returnVar <- case t of
    Void _ -> return Nothing
    _ -> do
      loc <- freshTemp $ name ++ "-return"
      modify $ \s -> s { varTypes = Map.insert loc (transType t) (varTypes s) }
      return $ Just (transType t, loc)
  emit $ Ilabel lentry
  beforeBlock <- gets currentBlock
  env <- ask
  env' <- foldM transArg env (zip args [0..])
  let env'' = case returnVar of
                Nothing -> env' { returnLabel = returnLabel, returnVar = Nothing }
                Just val -> env' {
                            varEnv = Map.insert (name ++ "-return") val (varEnv env'),
                            returnLabel = returnLabel,
                            returnVar = Just (name ++ "-return")
                          }
  local (const env'') $ transBlock block
  returned <- hasTerminated
  -- if function not returned cos it is void and we don't need to call return
  unless returned $ do
    emit $ Ijmp returnLabel
  emit $ Ilabel returnLabel
  case returnVar of
    Just (typ, val) -> emit $ Iret typ (VLocal val)
    Nothing -> emit $ Iret TVoid VVoid
  afterBlock <- gets currentBlock
  -- after function body is translated, update the function start and end blocks
  modify $ \s -> s { funs = Map.adjust (\f ->
    f { fun_start = beforeBlock, fun_end = afterBlock }) name (funs s) }
transTopDef (TDefFun p (FnDefNoR pos name args block)) = do
  transTopDef (TDefFun p (FnDef pos (Void pos) name args block))
transTopDef (TDefCl _ (ClDef _ (Ident name) cl_blocks)) = do
  mapM_ (generateClBlock name) cl_blocks
transTopDef (TDefCl _ (ClDefIn _ (Ident name) (Ident parent) cl_blocks)) = do
  mapM_ (generateClBlock name) cl_blocks

generateClBlock :: String -> ClBlock -> CodeGen ()
generateClBlock class_name (ClBFn _ (FnDef pos t (Ident f_name) args block)) = do
  s <- get
  let name = class_name ++ "_" ++ f_name
  case Map.lookup class_name (globalClasses s) of
    Just cls -> do
      -- we create a new block for loading variables
      class_val_label <- freshLabel $ class_name ++ "_val_load"
      emit $ Ilabel class_val_label
      val_load_block <- gets currentBlock
      -- first we add a class variables to local env as local variables
      let sorted_names = map snd (clsFields cls)
      locations <- mapM (\name -> freshTemp $ class_name ++ "_" ++ name) sorted_names
      env <- ask
      let new_locals = zip3 sorted_names (map fst (clsFields cls)) locations
      newEnv <- foldM (\env (name, typ, loc) ->
        return env { varEnv = Map.insert name (typ, loc) (varEnv env) }) env new_locals
      -- then we add a "self" variable to the local env
      self_loc <- freshTemp $ class_name ++ "_self"
      emit $ Iassing self_loc (TLoc TByte) (VParam $ show 0)
      newEnv <- return newEnv { varEnv = Map.insert "self" (TClassDummy class_name, self_loc) (varEnv newEnv) }
      -- then we translate the function body as usual
      local (const newEnv) $ do
        transTopDef (TDefFun Nothing (FnDef pos t (Ident name)
          (Arg Nothing (Void Nothing) (Ident "dummy"):args) block))
      s <- get
      -- we get the used vals in the function
      let (usedVars, startBlock, endBlock) = case Map.lookup name (funs s) of
                      Just (FunDef _ _ startBlock endBlock) ->
                        (foldl' Set.union Set.empty
                          [blockVars | (blockId, blockVars) <- Map.toList (blockVariables s),
                            blockId >= startBlock && blockId <= endBlock], startBlock, endBlock)
                      Nothing -> error $ "Function " ++ name ++ " not found in funs"
          usedVars_list = Set.toList usedVars
          usedVarsLocals = filter (\(_, _, loc) -> loc `elem` usedVars_list) new_locals
      -- set the currect block to the class_val_label
      curr_block <- gets currentBlock
      modify $ \s -> s { currentBlock = val_load_block }
      local (const newEnv) $ do
        -- we load the used vals from the class to the local variables
        loadUsedVars usedVarsLocals class_name
      -- wa add a used vars to the global types map
      mapM_ (\(name, typ, loc) -> modify $ \s -> s { varTypes = Map.insert loc typ (varTypes s) }) usedVarsLocals
      -- get the start block label
      startBlockLabel <- gets $ \s -> case Map.lookup startBlock (code s) of
                                        Just block -> label block
                                        Nothing -> error $ "Block " ++ show startBlock ++ " not found in code"
      emit $ Ijmp startBlockLabel
      modify $ \s -> s { currentBlock = curr_block }
      -- change the function start block to the class_val_label
      modify $ \s -> s { funs = Map.adjust (\f -> f { fun_start = val_load_block }) name (funs s) }
      -- we create a new block for storing variables
      class_val_store_label <- freshLabel $ class_name ++ "_val_store"
      emit $ Ilabel class_val_store_label
      store_block <- gets currentBlock
      -- we store the used vals from the local variables to the class
      local (const newEnv) $ do
        storeUsedVars usedVarsLocals class_name
      -- get the last instruction of endBlock
      endBlockInstrs <- gets $ \s -> case Map.lookup endBlock (code s) of
                                       Just block -> instrs block
                                       Nothing -> error $ "Block " ++ show endBlock ++ " not found in code"
      let lastInstr = last endBlockInstrs
      -- modify the last instruction to jump to the class_val_store_label
      modify $ \s -> s { code = Map.adjust (\b -> b
        { instrs = init endBlockInstrs ++ [Ijmp class_val_store_label],
          outNodes = [class_val_store_label],
          terminator = JUMP class_val_store_label
        }) endBlock (code s) }
      -- emit the last instruction of the endBlock
      emit lastInstr
      -- set the store_block as the function end block
      modify $ \s -> s { funs = Map.adjust (\f -> f { fun_end = store_block }) name (funs s) }
      return ()
    Nothing -> error $ "Class " ++ class_name ++ " not found in globalClasses"
generateClBlock class_name (ClBFn _ (FnDefNoR pos (Ident name) args block)) =
  generateClBlock class_name (ClBFn pos (FnDef pos (Void pos) (Ident name) args block))
generateClBlock _ _  = return ()

loadUsedVars :: [(String, AbsEspresso.Type, String)] -> String -> CodeGen ()
loadUsedVars locals class_name = do
  mapM_ (\(name, typ, loc) -> do
      (_, tmp) <- getClassField (TClassDummy class_name, VParam $ show 0) name
      setLocal name tmp
      return ()
    ) locals

storeUsedVars :: [(String, AbsEspresso.Type, String)] -> String -> CodeGen ()
storeUsedVars locals class_name = do
  mapM_ (\(name, typ, _) -> do
      (_, loc) <- getLocal name
      setClassField (TClassDummy class_name, VParam $ show 0) name loc
      return ()
    ) locals

transArg :: Env -> (Arg, Int) -> CodeGen Env
transArg env (Arg _ t (Ident name), index) = do
  loc <- freshTemp name
  let typ = transType t
  if typ == TVoid
  then return env
  else do
    s <- get
    -- add the new local variable to the environment
    modify $ \s -> s { defs = Map.insertWith Set.union loc (Set.singleton (label (code s Map.! currentBlock s))) (defs s) }
    modify $ \s -> s { varTypes = Map.insert loc typ (varTypes s) }
    -- add inclsion to copy the argument to the local variable
    case typ of
      TAclass _ -> do
        addArrayClass typ
      _ -> return ()
    emit $ Iassing loc typ (VParam $ show index)
    return $ env { varEnv = Map.insert name (transType t, loc) (varEnv env) }

transBlock :: Block -> CodeGen ()
transBlock (Block _ stmts) = do
  env <- ask
  foldM_ (\env stmt -> local (const env) $ transStmt stmt) env stmts

transStmt :: Stmt -> CodeGen Env
transStmt (Empty _) = ask
transStmt (BStmt _ block) = do
  transBlock block
  ask
transStmt (Decl _ typ items) = do
  env <- ask
  foldM (\env item -> local (const env) $ transItem typ item) env items
transStmt (Ass _ (Ident ident) expr) = do
  (typ, val) <- genExpr expr
  setLocal ident val
  ask
transStmt (Incr _ (Ident ident)) = do
  (typ, var) <- getLocal ident
  res <- freshTemp "tmp"
  emit $ Ibinop Add res typ var (VConst 1)
  setLocal ident (VLocal res)
  ask
transStmt (Decr _ (Ident ident)) = do
  (typ, var) <- getLocal ident
  res <- freshTemp "tmp"
  emit $ Ibinop Sub res typ var (VConst 1)
  setLocal ident (VLocal res)
  ask
transStmt (Ret _ expr) = do
  (typ, val) <- genExpr expr
  emit $ Iret typ val
  ask
transStmt (VRet _) = do
  emit $ Iret TVoid VVoid
  ask
transStmt (Cond _ expr stmt) = do
  ltrue <- freshLabel "if-true"
  lfalse <- freshLabel "if-end"
  genCond expr ltrue lfalse
  emit $ Ilabel ltrue
  transStmt stmt
  emit $ Ijmp lfalse
  emit $ Ilabel lfalse
  ask
transStmt (CondElse _ expr stmt1 stmt2) = do
  ltrue <- freshLabel "if-true"
  lfalse <- freshLabel "if-false"
  lend <- freshLabel "if-end"
  genCond expr ltrue lfalse
  emit $ Ilabel ltrue
  transStmt stmt1
  stmt1terminated <- hasTerminated
  emit $ Ijmp lend
  emit $ Ilabel lfalse
  transStmt stmt2
  stmt2terminated <- hasTerminated
  -- if both branches are terminated (ret was called)
  -- then we do not need to emit the lend label
  if stmt1terminated && stmt2terminated
    then ask
    else do
      emit $ Ijmp lend
      emit $ Ilabel lend
      ask
transStmt (While _ expr stmt) = do
  lbegin <- freshLabel "while-begin"
  lcond <- freshLabel "while-cond"
  lend <- freshLabel "while-end"
  emit $ Ijmp lcond
  emit $ Ilabel lbegin
  transStmt stmt
  emit $ Ijmp lcond
  emit $ Ilabel lcond
  -- if the condition is always true, then we do not need to 
  -- generate the condition and the lend block
  case expr of
    ELitTrue _ -> do
      emit $ Ijmp lbegin
      ask
    _ -> do
      genCond expr lbegin lend
      emit $ Ilabel lend
      ask
transStmt (SExp _ expr) = do
  _ <- genExpr expr
  ask
-- Arrays
transStmt (AAss _ (Ident name) expr1 expr2) = do
  (atyp, cls) <- getLocal name
  (typ, val) <- genExpr expr2
  (_, index) <- genExpr expr1
  (_, array) <- getClassField (TClassDummy (showType atyp), cls) "array"
  elementptr <- freshTemp "tmp"
  emit $ Igetptr elementptr typ array [(TInt, index)]
  emit $ Istore typ elementptr val
  ask
transStmt (AIncr pos (Ident name) expr) = do
  (atyp, cls) <- getLocal name
  (_, index) <- genExpr expr
  (arr_type, array) <- getClassField (TClassDummy (showType atyp), cls) "array"
  let typ = case arr_type of
              TLoc t -> t
  elementptr <- freshTemp "tmp"
  emit $ Igetptr elementptr typ array [(TInt, index)]
  val <- freshTemp "tmp"
  emit $ Iload val typ (VLocal elementptr)
  res <- freshTemp "tmp"
  emit $ Ibinop Add res typ (VLocal val) (VConst 1)
  emit $ Istore typ elementptr (VLocal res)
  ask
transStmt (ADecr pos (Ident name) expr) = do
  (atyp, cls) <- getLocal name
  (_, index) <- genExpr expr
  (arr_type, array) <- getClassField (TClassDummy (showType atyp), cls) "array"
  let typ = case arr_type of
              TLoc t -> t
  elementptr <- freshTemp "tmp"
  emit $ Igetptr elementptr typ array [(TInt, index)]
  val <- freshTemp "tmp"
  emit $ Iload val typ (VLocal elementptr)
  res <- freshTemp "tmp"
  emit $ Ibinop Sub res typ (VLocal val) (VConst 1)
  emit $ Istore typ elementptr (VLocal res)
  ask
transStmt (ForEach _ t (Ident name) (Ident arr) stmt) = do
  (atyp, lc) <- getLocal arr
  let cls = (TClassDummy (showType atyp), lc)
  (arr_type, array) <- getClassField cls "array"
  let typ = case arr_type of
              TLoc t -> t
  (_, length) <- getClassField cls "length"
  -- set i = 0
  envI <- transItem (Int Nothing) (Init Nothing (Ident "iForLoop1") (ELitInt Nothing 0))
  local (const envI) $ do
    lend <- freshLabel "for-end"
    lbegin <- freshLabel "for-begin"
    lcond <- freshLabel "for-cond"
    emit $ Ijmp lcond
    emit $ Ilabel lbegin
    -- get current element
    (_, i) <- getLocal "iForLoop1"
    element_ptr <- freshTemp "tmp"
    emit $ Igetptr element_ptr typ array [(TInt, i)]
    element <- freshTemp "tmp"
    emit $ Iload element typ (VLocal element_ptr)
    envA <- transItem t (NoInit Nothing (Ident name))
    local (const envA) $ do
      -- set current element to the variable
      setLocal name (VLocal element)
      transStmt stmt
    stmt_terminated <- hasTerminated
    i_plus_1 <- freshTemp "tmp"
    emit $ Ibinop Add i_plus_1 TInt i (VConst 1)
    setLocal "iForLoop1" (VLocal i_plus_1)
    emit $ Ijmp lcond
    emit $ Ilabel lcond
    copare_result <- freshTemp "tmp"
    emit $ Icmp AbsEspresso.LTH copare_result TInt i length
    if stmt_terminated
      then do
        emit $ Ijmp lbegin
      else do
        emit $ Ibr (VLocal copare_result) lbegin lend
        emit $ Ilabel lend
  ask
-- Classes
transStmt (CVAss _ (Ident class_name) (Ident val_name) expr) = do
  (_, val) <- genExpr expr
  loc <- getLocal class_name
  setClassField loc val_name val
  ask

-- translate a single item in a declaration
-- if the item is not initialized, then it will be initialized to 0
transItem :: AbsLatte.Type -> Item -> CodeGen Env
transItem t (NoInit _ (Ident name)) = do
  reg <- freshTemp name
  let typ = transType t
  -- add the new local variable to defs and varTypes
  modify $ \s -> s { defs = Map.insertWith Set.union reg (Set.singleton (label (code s Map.! currentBlock s))) (defs s) }
  modify $ \s -> s { varTypes = Map.insert reg typ (varTypes s) }
  -- setting the default value of the variable
  case typ of
    TString -> do
      str <- addGlobalString ""
      emit $ Iassing reg typ str
    (TAclass _) -> emit $ Iinttoptr reg TInt (VConst 0) typ
    (TClassDummy _) -> emit $ Iinttoptr reg TInt (VConst 0) typ
    _ -> emit $ Iassing reg typ (VConst 0)
  env <- ask
  -- add the new local variable to the environment
  return $ env { varEnv = Map.insert name (typ, reg) (varEnv env) }
transItem t (Init _ (Ident name) expr) = do
  let typp = transType t
  reg <- freshTemp name
  (typ, val) <- genExpr expr
  -- add the new local variable to defs and varTypes
  modify $ \s -> s { defs = Map.insertWith Set.union reg (Set.singleton (label (code s Map.! currentBlock s))) (defs s) }
  modify $ \s -> s { varTypes = Map.insert reg typp (varTypes s) }
  -- initialize the variable to the value of the expression
  emit $ Iassing reg typ val
  env <- ask
  -- add the new local variable to the environment
  return $ env { varEnv = Map.insert name (typ, reg) (varEnv env) }

transRelOp :: AbsLatte.RelOp -> AbsEspresso.RelOp
transRelOp (AbsLatte.LTH _) = AbsEspresso.LTH
transRelOp (AbsLatte.LE _) = AbsEspresso.LE
transRelOp (AbsLatte.GTH _) = AbsEspresso.GTH
transRelOp (AbsLatte.GE _) = AbsEspresso.GE
transRelOp (AbsLatte.EQU _) = AbsEspresso.EQU
transRelOp (AbsLatte.NE _) = AbsEspresso.NE

getReg :: Val -> String
getReg (VLocal r) = r
getReg _ = error "Expected local variable"

transType :: AbsLatte.Type -> AbsEspresso.Type
transType (AbsLatte.Int _) = AbsEspresso.TInt
transType (AbsLatte.Bool _) = AbsEspresso.TBool
transType (AbsLatte.Void _) = AbsEspresso.TVoid
transType (AbsLatte.Str _) = AbsEspresso.TString
transType (AbsLatte.Array _ t) = AbsEspresso.TAclass (transType t)
transType (AbsLatte.Class _ (Ident name)) = AbsEspresso.TClassDummy name

elemSize :: AbsEspresso.Type -> Int
elemSize AbsEspresso.TBool = 1
elemSize AbsEspresso.TByte = 1
elemSize AbsEspresso.TInt = 4
elemSize AbsEspresso.TBInt = 8
elemSize (AbsEspresso.TLoc _) = 8
elemSize AbsEspresso.TString = 8
elemSize (AbsEspresso.TArray t _) = 8
elemSize (AbsEspresso.TClassDummy _) = 8
elemSize (AbsEspresso.TAclass _) = 8
elemSize (AbsEspresso.TFunction _ _) = 8

showType :: AbsEspresso.Type -> String
showType TInt = "int"
showType TBInt = "bigint"
showType TByte = "byte"
showType TBool = "bool"
showType TVoid = "void"
showType TString = "string"
showType (TAclass t) = "array_" ++ showType t
showType (TLoc t) = showType t ++ "_loc"
showType (TArray t n) = showType t ++ "[" ++ show n ++ "]"
showType (TClassDummy name) = name

transArgType :: Arg -> AbsEspresso.Type
transArgType (Arg _ t _) = transType t