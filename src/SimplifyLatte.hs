-- Simple module to simplify Latte code
-- it is necessery to implyfile at least a if (true) { ... } else { ... } statement
-- for correctnes of returning value of function

module SimplifyLatte where

import AbsLatte
simplifyBoolExpr :: Expr -> Expr
simplifyBoolExpr (ERel _ e1 op e2) = do
  let e1' = simplifyExpression e1
  let e2' = simplifyExpression e2
  case (e1', e2') of
    (ELitInt _ i1, ELitInt _ i2) -> simplifyRelOp i1 op i2
    _ -> ERel Nothing e1' op e2'
simplifyBoolExpr (EAnd _ e1 e2) = do
  let e1' = simplifyBoolExpr e1
  let e2' = simplifyBoolExpr e2
  case (e1', e2') of
    (ELitTrue _, _) -> e2'
    (ELitFalse _, _) -> ELitFalse Nothing
    (_, ELitTrue _) -> e1'
    _ -> EAnd Nothing e1' e2'
simplifyBoolExpr (EOr _ e1 e2) = do
  let e1' = simplifyBoolExpr e1
  let e2' = simplifyBoolExpr e2
  case (e1', e2') of
    (ELitTrue _, _) -> ELitTrue Nothing
    (ELitFalse _, _) -> e2'
    (_, ELitFalse _) -> e1'
    _ -> EOr Nothing e1' e2'
simplifyBoolExpr (AbsLatte.Not _ e) = do
  let e' = simplifyBoolExpr e
  case e' of
    ELitTrue _ -> ELitFalse Nothing
    ELitFalse _ -> ELitTrue Nothing
    _ -> AbsLatte.Not Nothing e'
simplifyBoolExpr e = e

simplifyRelOp :: Integer -> AbsLatte.RelOp -> Integer -> Expr
simplifyRelOp i1 (AbsLatte.LTH _) i2 = if i1 < i2 then ELitTrue Nothing else ELitFalse Nothing
simplifyRelOp i1 (AbsLatte.LE _) i2 = if i1 <= i2 then ELitTrue Nothing else ELitFalse Nothing
simplifyRelOp i1 (AbsLatte.GTH _) i2 = if i1 > i2 then ELitTrue Nothing else ELitFalse Nothing
simplifyRelOp i1 (AbsLatte.GE _) i2 = if i1 >= i2 then ELitTrue Nothing else ELitFalse Nothing
simplifyRelOp i1 (AbsLatte.EQU _) i2 = if i1 == i2 then ELitTrue Nothing else ELitFalse Nothing
simplifyRelOp i1 (AbsLatte.NE _) i2 = if i1 /= i2 then ELitTrue Nothing else ELitFalse Nothing

simplifyExpression :: Expr -> Expr
simplifyExpression (EAdd _ e1 op e2) = do
  let e1' = simplifyExpression e1
  let e2' = simplifyExpression e2
  case (e1', e2') of
    (ELitInt _ i1, ELitInt _ i2) -> case op of
      Plus _ -> ELitInt Nothing (i1 + i2)
      Minus _ -> ELitInt Nothing (i1 - i2)
    _ -> EAdd Nothing e1' op e2'
simplifyExpression (EMul _ e1 op e2) = do
  let e1' = simplifyExpression e1
  let e2' = simplifyExpression e2
  case (e1', e2') of
    (ELitInt _ i1, ELitInt _ i2) -> case op of
      Times _ -> ELitInt Nothing (i1 * i2)
      Div _ -> ELitInt Nothing (i1 `div` i2)
      Mod _ -> if i1 < 0 then ELitInt Nothing (-(abs i1 `mod` i2))
                         else ELitInt Nothing (i1 `mod` i2)
    _ -> EMul Nothing e1' op e2'
simplifyExpression e@(ERel _ e1 op e2) = simplifyBoolExpr e
simplifyExpression e@(EAnd _ e1 e2) = simplifyBoolExpr e
simplifyExpression e@(EOr _ e1 e2) = simplifyBoolExpr e
simplifyExpression (AbsLatte.Neg _ e) = do
  let e' = simplifyExpression e
  case e' of
    ELitInt _ i -> ELitInt Nothing (-i)
    _ -> AbsLatte.Neg Nothing e'
simplifyExpression e@(AbsLatte.Not _ e1) = simplifyBoolExpr e
simplifyExpression e@(EApp _ ident args) = EApp Nothing ident (map simplifyExpression args)
-- Arrays
simplifyExpression e@(AIndex _ ident index) = AIndex Nothing ident (simplifyExpression index)
simplifyExpression e@(NewArray _ t size) = NewArray Nothing t (simplifyExpression size)
-- Classes
simplifyExpression e@(ECApp _ ident method args) = ECApp Nothing ident method (map simplifyExpression args)
simplifyExpression e = e

simplifyStatement :: Stmt -> Stmt
simplifyStatement b@(BStmt p (Block _ stmts)) = BStmt p (Block Nothing (map simplifyStatement stmts))
simplifyStatement (Cond p e stmt) =
  let e' = simplifyBoolExpr e in

    case e' of
      ELitTrue _ -> simplifyStatement stmt
      ELitFalse _ -> Empty p
      _ -> Cond p e' (simplifyStatement stmt)
simplifyStatement (CondElse p e stmt1 stmt2) =
  let e' = simplifyBoolExpr e in
    case e' of
      ELitTrue _ -> simplifyStatement stmt1
      ELitFalse _ -> simplifyStatement stmt2
      _ -> CondElse p e' (simplifyStatement stmt1) (simplifyStatement stmt2)
simplifyStatement (While p e stmt) =
  let e' = simplifyBoolExpr e in
    case e' of
      ELitFalse _ -> Empty p
      _ -> While p e' (simplifyStatement stmt)
simplifyStatement (SExp p e) = SExp p (simplifyExpression e)
-- Arrays
simplifyStatement (AAss p ident index val) = AAss p ident (simplifyExpression index) (simplifyExpression val)
simplifyStatement (AIncr p ident index) = AIncr p ident (simplifyExpression index)
simplifyStatement (ADecr p ident index) = ADecr p ident (simplifyExpression index)
simplifyStatement (ForEach p t ident arr stmt) = ForEach p t ident arr (simplifyStatement stmt)
-- Classes
simplifyStatement (CVAss p ident field val) = CVAss p ident field (simplifyExpression val)
simplifyStatement s = s

simplifyProgram :: Program -> Program
simplifyProgram (Program p topDefs) = Program p (map simplifyTopDef topDefs)

simplifyTopDef :: TopDef -> TopDef
simplifyTopDef (TDefFun pos (FnDef p retType ident args block)) = 
  TDefFun pos (FnDef p retType ident args (simplifyBlock block))
simplifyTopDef (TDefFun p (FnDefNoR pos name args block)) = 
  TDefFun p (FnDefNoR pos name args (simplifyBlock block))
simplifyTopDef (TDefCl p (ClDef pos (Ident name) cl_blocks)) =
  TDefCl p (ClDef pos (Ident name) (map simplifyClBlock cl_blocks))
simplifyTopDef (TDefCl p (ClDefIn pos name parent cl_blocks)) =
  TDefCl p (ClDefIn pos name parent (map simplifyClBlock cl_blocks))

simplifyBlock :: Block -> Block
simplifyBlock (Block p stmts) = Block p (map simplifyStatement stmts)

simplifyClBlock :: ClBlock -> ClBlock
simplifyClBlock (ClBFn p (FnDef pos t (Ident name) args block)) = 
  ClBFn p (FnDef pos t (Ident name) args (simplifyBlock block))
simplifyClBlock (ClBFn p (FnDefNoR pos (Ident name) args block)) =
  ClBFn p (FnDefNoR pos (Ident name) args (simplifyBlock block))
simplifyClBlock cl_block = cl_block
