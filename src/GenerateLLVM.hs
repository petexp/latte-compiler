module GenerateLLVM where

import AbsEspresso
import GenerateEspresso
import qualified Data.Map as Map
import Data.List (intercalate)

-- module to generate LLVM code from Espresso code

generateLLVM :: CodeGenState -> String
generateLLVM state = unlines $ generateGlobalStrings (globalStrings state)
                      ++ generateFunctionDeclarations (funs state)
                      ++ concatMap (uncurry (generateFunction state)) (Map.toList (funs state))

-- generate global strings
generateGlobalStrings :: Map.Map String Val -> [String]
generateGlobalStrings = Map.foldrWithKey (\str val acc -> generateString str val : acc) []

generateString :: String -> Val -> String
generateString str (VGlobal n) = "@" ++ n
  ++ " = private unnamed_addr constant [" ++ show (length str + 1) ++ " x i8] c\""
  ++ escapeString str ++ "\\00\""
generateString _ _ = error "Expected global variable"

escapeString :: String -> String
escapeString = concatMap escapeChar
  where
    escapeChar '"' = "\\22"
    escapeChar '\\' = "\\5C"
    escapeChar c = [c]

-- generate function declarations
generateFunctionDeclarations :: Map.Map FunName FunDef -> [String]
generateFunctionDeclarations =
  Map.foldrWithKey (\name funDef acc -> generateFunctionDeclaration name funDef : acc) []

generateFunctionDeclaration :: FunName -> FunDef -> String
generateFunctionDeclaration name funDef
  | fun_start funDef /= -1 && fun_end funDef == -1 = "declare "
    ++ show (fun_return funDef) ++ " @" ++ name ++ "(" ++ generateArgs (fun_args funDef) ++ ")"
  | otherwise = ""

-- generate define for library functions
generateFunction :: CodeGenState -> FunName -> FunDef -> [String]
generateFunction state name funDef
  | fun_start funDef == -1 || fun_end funDef == -1 = []
  | otherwise =
    [ "define " ++ show (fun_return funDef) ++ " @" ++ name
      ++ "(" ++ generateArgs (fun_args funDef) ++ ") {"
    ] ++ generateBlocks (fun_start funDef) (fun_end funDef) (code state) ++ ["}"]

generateArgs :: [Type] -> String
generateArgs args = intercalate ", " (zipWith showArg args [0..])
  where
    showArg :: Type -> Int -> String
    showArg t i = show t ++ " %p" ++ show i

generateBlocks :: Int -> Int -> Map.Map Int BasicBlock -> [String]
generateBlocks startLabel endLabel blocks = concatMap generateBlock (Map.toList blocks)
  where
    generateBlock (label, block)
      | label >= startLabel && label <= endLabel = map (addTab . show) (instrs block)
      | otherwise = []

addTab :: String -> String
addTab line
  | last line == ':' = line
  | otherwise = "\t" ++ line

instance Show Type where
  show TInt = "i32"
  show TBInt = "i64"
  show TByte = "i8"
  show TBool = "i1"
  show TVoid = "void"
  show (TLoc t) = show t ++ "*"
  show (TArray t n) = "[" ++ show n ++ " x " ++ show t ++ "]"
  show (TClassDummy s) = "i8*"
  show TString = "i8*"
  show (TAclass t) = "i8*"
  show (TFunction t ts) = show t ++ " (" ++ intercalate ", " (map show ts) ++ ")*"

instance Show Val where
  show (VConst n) = show n
  show (VParam n) = "%p" ++  n
  show (VLocal n) = "%" ++  n
  show (VGlobal n) = "@" ++  n
  show VVoid = ""


instance Show BinOp where
  show Add = "add"
  show Sub = "sub"
  show Mul = "mul"
  show Div = "sdiv"
  show And = "and"
  show Or = "or"
  show Xor = "xor"

instance Show RelOp where
  show LTH = "slt"
  show LE = "sle"
  show GTH = "sgt"
  show GE = "sge"
  show EQU = "eq"
  show NE = "ne"

instance Show Instr where
  show (Iret t n) = "ret " ++ show t ++ " " ++ show n
  show (Icall r t f as)
    | t == TVoid = "call " ++ show t ++ " " ++ show f ++ "(" ++ intercalate ", " (map showArg as) ++ ")"
    | otherwise = "%" ++ r ++ " = call " ++ show t ++ " " ++ show f ++ "(" ++ intercalate ", " (map showArg as) ++ ")"
    where showArg (t, v) = show t ++ " " ++ show v
  show (Istore t loc val) = "store " ++ show t ++ " " ++ show val ++ ", " ++ show t ++ "* %" ++ loc
  show (Ibinop op tmp t v1 v2) = "%" ++ tmp ++ " = " ++ show op ++ " " ++ show t ++ " " ++ show v1 ++ ", " ++ show v2
  show (Icmp op tmp t v1 v2) = "%" ++ tmp ++ " = icmp " ++ show op ++ " " ++ show t ++ " " ++ show v1 ++ ", " ++ show v2
  show (Imod tmp t v1 v2) = "%" ++ tmp ++ " = srem " ++ show t ++ " " ++ show v1 ++ ", " ++ show v2
  show (Ijmp label) = "br label %" ++ label
  show (Ibr cond ltrue lfalse) = "br i1 " ++ show cond ++ ", label %" ++ ltrue ++ ", label %" ++ lfalse
  show (Iload tmp t val) = "%" ++ tmp ++ " = load " ++ show t ++ ", " ++ show t ++ "* " ++ show val
  show (Ialloc tmp t) = "%" ++ tmp ++ " = alloca " ++ show t
  show (Iphi tmp t vs) = "%" ++ tmp ++ " = phi " ++ show t ++ " " ++ intercalate ", " (map showPhi vs)
    where showPhi (v, l) = "[ " ++ show v ++ ", %" ++ l ++ " ]"
  show (Ilabel label) = label ++ ":"
  show (Igetptr tmp t val1 vals) = "%" ++ tmp ++ " = getelementptr " ++ show t ++ ", "
                              ++ show t ++ "* " ++ show val1 ++ concatMap showVal vals
    where showVal (t, v) = ", " ++ show t ++ " " ++ show v
  show (Ibitcast tmp t val t') = "%" ++ tmp ++ " = bitcast " ++ show t ++ " " ++ show val ++ " to " ++ show t'
  show (Iptrtoint tmp t val t') = "%" ++ tmp ++ " = ptrtoint " ++ show t ++ " " ++ show val ++ " to " ++ show t'
  show (Iinttoptr tmp t val t') = "%" ++ tmp ++ " = inttoptr " ++ show t ++ " " ++ show val ++ " to " ++ show t'

