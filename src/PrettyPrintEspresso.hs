-- Prietty printing for Espresso AST
-- very usful for displaying CFG

module PrettyPrintEspresso where

import AbsEspresso
import Data.List (intercalate)


instance Show Type where
  show TInt = "int"
  show TBInt = "bigint"
  show TByte = "byte"
  show TBool = "bool"
  show TVoid = "void"
  show (TLoc t) = show t ++ "*"
  show (TArray t n) = show t ++ "[" ++ show n ++ "]"
  show (TClassDummy s) = s
  show TString = "string"
  show (TAclass t) = "[" ++ show t ++ "]"
  show (TFunction retType argTypes) = show retType ++ "(" ++ intercalate ", " (map show argTypes) ++ ")"

instance Show Val where
  show (VConst n) = show n
  show (VParam n) = "%" ++ n
  show (VLocal n) = n
  show (VGlobal n) = "@" ++ n
  show VVoid = ""

instance Show BinOp where
  show Add = "+"
  show Sub = "-"
  show Mul = "*"
  show Div = "/"
  show And = "&&"
  show Or = "||"
  show Xor = "^"

instance Show RelOp where
  show LTH = "<"
  show LE = "<="
  show GTH = ">"
  show GE = ">="
  show EQU = "=="
  show NE = "!="

instance Show Instr where
  show (Iret t n) = "return " ++ show n
  show (Icall r t f as)
    | t == TVoid = "call " ++ show f ++ "(" ++ intercalate ", " (map showArg as) ++ ")"
    | otherwise = r ++ " = call " ++ show f ++ "(" ++ intercalate ", " (map showArg as) ++ ")"
    where showArg (t, v) = show v
  show (Istore t loc val) = "store " ++ show val ++ " in " ++ loc
  show (Ibinop op tmp t v1 v2) = tmp ++ " = " ++ show v1 ++ " " ++ show op ++ " " ++ show v2
  show (Icmp op tmp t v1 v2) = tmp ++ " = " ++ show v1 ++ " " ++ show op ++ " " ++ show v2
  show (Imod tmp t v1 v2) = tmp ++ " = " ++ show v1 ++ " % " ++ show v2
  show (Ijmp label) = "jump to " ++ label
  show (Ibr cond ltrue lfalse) = "if " ++ show cond ++ " jump to " ++ ltrue ++ " else jump to " ++ lfalse
  show (Iload tmp t val) = tmp ++ " = load " ++ show val
  show (Ialloc tmp t) = tmp ++ " = alloc " ++ show t
  show (Iphi tmp t vs) = tmp ++ " = phi " ++ intercalate ", " (map showPhi vs)
    where showPhi (v, l) = "[ " ++ show v ++ ", " ++ l ++ " ]"
  show (Ilabel label) = label ++ ":"
  show (Igetptr tmp t val1 vals) = tmp ++ " = getptr " ++ show val1 ++ concatMap showVal vals
    where showVal (t, v) = ", " ++ show v
  show (Ibitcast tmp t val t') = tmp ++ " = bitcast " ++ show val ++ " to " ++ show t'
  show (Iptrtoint tmp t val t') = tmp ++ " = ptrtoint " ++ show val ++ " to " ++ show t'
  show (Iinttoptr tmp t val t') = tmp ++ " = inttoptr " ++ show val ++ " to " ++ show t'
  show (Iassing tmp t val) = tmp ++ " = " ++ show val

