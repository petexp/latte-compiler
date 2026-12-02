module AbsEspresso where
import Control.Concurrent.STM (TArray)

type FunName = String
type Label = String
type Loc = String
type Tmp = String
type Length = Int

data Instr
  =
    Iret Type Val
  | Icall Tmp Type Val [(Type, Val)]
  | Istore Type Loc Val
  | Iassing Tmp Type Val
  | Ibinop BinOp Tmp Type Val Val
  | Icmp RelOp Tmp Type Val Val
  | Imod Tmp Type Val Val
  | Ijmp Label
  | Ibr Val Label Label
  | Ilabel Label
  | Iphi Tmp Type [(Val, Label)]
  | Ialloc Tmp Type
  | Iload Tmp Type Val
  | Igetptr Tmp Type Val [(Type, Val)]
  | Ibitcast Tmp Type Val Type
  | Iptrtoint Tmp Type Val Type
  | Iinttoptr Tmp Type Val Type
  | Iempty
  deriving (Eq, Ord, Read)

data Type = TInt | TByte | TBool | TVoid | TBInt | TLoc Type 
            | TClassDummy String | TArray Type Length | TString | TAclass Type
            | TFunction Type [Type]
  deriving (Eq, Ord, Read)

data Val = VConst Int | VParam String | VLocal String | VGlobal String | VVoid
  deriving (Eq, Ord, Read)

data BinOp = Add | Sub | Mul | Div | And | Or | Xor
  deriving (Eq, Ord, Read)

data UnOp = Neg | Not
  deriving (Eq, Ord, Read)

data RelOp = LTH | LE | GTH | GE | EQU | NE 
  deriving (Eq, Ord, Read)

type Instrs = [Instr]
