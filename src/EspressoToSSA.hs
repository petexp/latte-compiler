-- module for generating Phi functions and renaming variables
-- using a standart SSA algorithm from Static Single Assignment Book
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use tuple-section" #-}
{-# HLINT ignore "Use lambda-case" #-}
module EspressoToSSA where

import qualified GenerateEspresso as GE
import AbsEspresso
import PrettyPrintEspresso
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (maximumBy)
import Data.Ord (comparing)
import Control.Monad.State
import Data.IntMap (update, fold)
import qualified Data.Bifunctor
import Debug.Trace

data Node = Node {
    label :: Label,
    instrs :: [Instr],
    dom :: Set.Set Label,
    df :: Set.Set Label,
    dominatedNodes :: Set.Set Label,
    children :: [Label],
    childrenDominated :: [Label],
    idom :: Label,
    renamedVariables :: Map.Map String String,
    visited :: Bool
} deriving (Show)

data CFG = CFG {
    node_order :: [Label],
    nodes :: Map.Map Label Node,
    neighbors :: Map.Map Label [Label],
    reverse_neighbors :: Map.Map Label [Label],
    entry :: Label,
    defs :: Map.Map String (Set.Set Label),
    varTypes :: Map.Map String Type
}

-- Convert Espresso code to SSA form
transEspressoToSSA :: GE.CodeGenState -> GE.CodeGenState
transEspressoToSSA state =
    let cfgs = codeStateToCFG state
        dominatorTrees = map computeDominators cfgs
        dominanceFrontiers = map computeDominanceFrontier dominatorTrees
        phiFunctions = map insertPhiFunctions dominanceFrontiers
        renamedVariables = map renameVariables phiFunctions
        copyPropagation = map optimiseCopyPropagation renamedVariables
        subExprElimination = map eliminateSubExp copyPropagation
        newCode = foldl (\acc cfg -> cfgToCode cfg (GE.labelsToBlocks state) acc) (GE.code state) subExprElimination
    in state { GE.code = newCode }

cfgToCode :: CFG -> Map.Map Label Int -> Map.Map Int GE.BasicBlock -> Map.Map Int GE.BasicBlock
cfgToCode cfg lToBlock codeMap =
    let blocks = nodes cfg
        (labels, blockNodes) = unzip (Map.toList blocks)
        blockInstr = map instrs blockNodes
        indexes = map (\label -> case Map.lookup label lToBlock of
                                    Just index -> index
                                    Nothing -> error $ "Label " ++ show label ++ " not found in lToBlock map") labels
    in foldl (\code (index, instr) -> Map.adjust (\block -> block { GE.instrs = instr }) index code) codeMap (zip indexes blockInstr)

-- Convert Espresso code to CFG

codeStateToCFG :: GE.CodeGenState -> [CFG]
codeStateToCFG state = map (createCFG state) (Map.toList (GE.funs state))

createCFG :: GE.CodeGenState -> (FunName, GE.FunDef) -> CFG
createCFG state (name, funDef) =
    let blocks = GE.code state
        entryLabel = case Map.lookup (GE.fun_start funDef) blocks of
                        Just block -> GE.label block
                        Nothing -> error $ "Block " ++ show (GE.fun_start funDef) ++ " not found in code map"
        relevantBlocks = Map.filterWithKey (\k _ -> k >= GE.fun_start funDef && k <= GE.fun_end funDef) blocks
        nodeOrder = map GE.label (Map.elems relevantBlocks)
        nodes = Map.fromList $ map (createNode relevantBlocks nodeOrder entryLabel) (Map.toList relevantBlocks)
        defs = Map.map (Set.filter (`Map.member` nodes)) (GE.defs state)
        neighbors = createNeighbors relevantBlocks
        reverseNeighbors = createReverseNeighbors neighbors
    in CFG {
        node_order = nodeOrder,
        nodes = nodes,
        neighbors = neighbors,
        reverse_neighbors = reverseNeighbors,
        entry = entryLabel,
        defs = defs,
        varTypes = GE.varTypes state
    }

createNode :: Map.Map Int GE.BasicBlock -> [Label] -> Label -> (Int, GE.BasicBlock) -> (Label, Node)
createNode blocks nodeOrder entryLabel (index, block) =
    let blockLabel = GE.label block
        domSet = if blockLabel == entryLabel then Set.singleton blockLabel else Set.fromList nodeOrder
    in (blockLabel, Node {
        label = blockLabel,
        instrs = GE.instrs block,
        dom = domSet,
        df = Set.empty,
        dominatedNodes = Set.empty,
        children = GE.outNodes block,
        childrenDominated = [],
        idom = "",
        renamedVariables = Map.empty,
        visited = False
    })

createNeighbors :: Map.Map Int GE.BasicBlock -> Map.Map Label [Label]
createNeighbors blocks = Map.fromListWith (++) $ concatMap extractNeighbors (Map.elems blocks)
  where
    extractNeighbors block = [(GE.label block, GE.outNodes block)]

createReverseNeighbors :: Map.Map Label [Label] -> Map.Map Label [Label]
createReverseNeighbors neighbors = Map.fromListWith (++) $ concatMap reverseEdges (Map.toList neighbors)
  where
    reverseEdges (from, tos) = [(to, [from]) | to <- tos]

-- Compute Dominator Tree

computeDominators :: CFG -> CFG
computeDominators cfg =
    let initialStabilised = Map.fromList [(label, False) | label <- node_order cfg]
        (finalNodes, _) = until (and . Map.elems . snd)
                                (updateDominators cfg)
                                (nodes cfg, initialStabilised)
        finalNodesWithIdom = Map.mapWithKey (computeIdom finalNodes) finalNodes
        finalNodesWithDominated =
            foldl updateDominatedNodes finalNodesWithIdom (node_order cfg)
    in cfg { nodes = finalNodesWithDominated }

updateDominators :: CFG -> (Map.Map Label Node, Map.Map Label Bool) -> (Map.Map Label Node, Map.Map Label Bool)
updateDominators cfg (nodes, stabilised) =
    let updatedNodes = Map.mapWithKey (updateNodeDominators cfg (reverse_neighbors cfg) nodes) nodes
        newStabilised = Map.mapWithKey (checkStabilised nodes updatedNodes) stabilised
    in (updatedNodes, newStabilised)

updateNodeDominators :: CFG -> Map.Map Label [Label] -> Map.Map Label Node -> Label -> Node -> Node
updateNodeDominators cfg reverseNeighbors nodes label node =
    if label == entry cfg
    then node { dom = Set.singleton label }
    else
        let newDom = Set.insert label $ foldr1 Set.intersection [dom (case Map.lookup pred nodes of
                                                                    Just n -> n
                                                                    Nothing -> error $ "Label " ++ show pred ++ " not found in nodes map") | pred <- case Map.lookup label reverseNeighbors of
                                                                                                                                                    Just preds -> preds
                                                                                                                                                    Nothing -> error $ "Label " ++ show label ++ " not found in reverseNeighbors map"]
        in node { dom = newDom }

checkStabilised :: Map.Map Label Node -> Map.Map Label Node -> Label -> Bool -> Bool
checkStabilised oldNodes newNodes label _ = dom (case Map.lookup label oldNodes of
                                                    Just n -> n
                                                    Nothing -> error $ "Label " ++ show label ++ " not found in oldNodes map") == dom (case Map.lookup label newNodes of
                                                                                                                                        Just n -> n
                                                                                                                                        Nothing -> error $ "Label " ++ show label ++ " not found in newNodes map")

computeIdom :: Map.Map Label Node -> Label -> Node -> Node
computeIdom nodes label node =
    let dominators = Set.delete label (dom node)
        idomLabel = if Set.null dominators then "" else maximumBy (comparing (Set.size . dom . (\l -> case Map.lookup l nodes of
                                                                                                        Just n -> n
                                                                                                        Nothing -> error $ "Label " ++ show l ++ " not found in nodes map"))) (Set.toList dominators)
    in node { idom = idomLabel }

updateDominatedNodes :: Map.Map Label Node -> Label -> Map.Map Label Node
updateDominatedNodes nodes label =
    let node = case Map.lookup label nodes of
                    Just n -> n
                    Nothing -> error $ "Label " ++ show label ++ " not found in nodes map"
        dominators = Set.toList (dom node)
        parent = idom node
        updatedNodes = foldl (flip (Map.adjust (\domNode -> domNode { dominatedNodes = Set.insert label (dominatedNodes domNode) }))
                             ) nodes dominators
        updatedNodes2 = if parent /= ""
                        then Map.adjust (\domNode -> domNode { childrenDominated = label : childrenDominated domNode }) parent updatedNodes
                        else updatedNodes
    in updatedNodes2

-- Compute Dominance Frontier

computeDominanceFrontier :: CFG -> CFG
computeDominanceFrontier cfg =
    let updatedNodes = foldr (updateNodeDF cfg) (nodes cfg) (Map.keys (nodes cfg))
    in cfg { nodes = updatedNodes }

updateNodeDF :: CFG -> Label -> Map.Map Label Node -> Map.Map Label Node
updateNodeDF cfg label nodes =
    foldl (\accNodes b -> updateDFLoop cfg accNodes label b) nodes (case Map.lookup label (neighbors cfg) of
                                                                        Just ns -> ns
                                                                        Nothing -> error $ "Label " ++ show label ++ " not found in neighbors map")

updateDFLoop :: CFG -> Map.Map Label Node -> Label -> Label -> Map.Map Label Node
updateDFLoop cfg nodes x b =
    if not (strictlyDominates nodes x b)
    then
        let node = case Map.lookup x nodes of
                        Just n -> n
                        Nothing -> error $ "Label " ++ show x ++ " not found in nodes map"
            newDF = Set.insert b (df node)
            newx = idom node
        in updateDFLoop cfg (Map.insert x (node { df = newDF }) nodes) newx b
    else nodes

strictlyDominates :: Map.Map Label Node -> Label -> Label -> Bool
strictlyDominates nodes x b = Set.member x (dom (case Map.lookup b nodes of
                                                    Just n -> n
                                                    Nothing -> error $ "Label " ++ show b ++ " not found in nodes map")) && x /= b

-- Insert Phi Functions

insertPhiFunctions :: CFG -> CFG
insertPhiFunctions cfg =
    let updatedNodes = foldl (insertPhiLoop cfg Set.empty) (nodes cfg) (Map.toList (defs cfg))
    in cfg { nodes = updatedNodes }

insertPhiLoop :: CFG -> Set.Set Label -> Map.Map Label Node -> (String, Set.Set Label) -> Map.Map Label Node
insertPhiLoop cfg f nodes (v, w) =
    if not (Set.null w)
    then
        let x = Set.elemAt 0 w
            w' = Set.delete x w
            dfSet = df $ case Map.lookup x nodes of
                            Just n -> n
                            Nothing -> error $ "Label " ++ show x ++ " not found in nodes map"
            (f', w'', updatedNodes) = foldl (insertPhiForVar cfg v) (f, w', nodes) dfSet
        in insertPhiLoop cfg f' updatedNodes (v, w'')
    else nodes

insertPhiForVar :: CFG -> String -> (Set.Set Label, Set.Set Label, Map.Map Label Node) -> Label -> (Set.Set Label, Set.Set Label, Map.Map Label Node)
insertPhiForVar cfg v (f, w, nodes) y =
    if not (y `Set.member` f)
    then
        let f' = Set.insert y f
            updatedNodes = insertPhiCode cfg nodes y v
        in if Set.member y (case Map.lookup v (defs cfg) of
                                Just s -> s
                                Nothing -> error $ "Variable " ++ show v ++ " not found in defs map")
           then (f', w, updatedNodes)
           else (f', Set.insert y w, updatedNodes)
    else (f, w, nodes)

insertPhiCode :: CFG -> Map.Map Label Node -> Label -> String -> Map.Map Label Node
insertPhiCode cfg nodes label v =
    let predecessors = case Map.lookup label (reverse_neighbors cfg) of
                            Just ps -> ps
                            Nothing -> error $ "Label " ++ show label ++ " not found in reverse_neighbors map"
        needToInsert = all (\pred -> needToInsertPhi cfg pred v) predecessors
        phiInstrs = Iphi v (case Map.lookup v (varTypes cfg) of
                                Just t -> t
                                Nothing -> error $ "Variable " ++ show v ++ " not found in varTypes map") (map (\pred -> (VLocal v, pred)) predecessors)
        updatedNodes = if needToInsert
                       then Map.adjust (\node -> node { instrs = let (x:xs) = instrs node in x : phiInstrs : xs }) label nodes
                       else nodes
    in updatedNodes

needToInsertPhi :: CFG -> Label -> String -> Bool
needToInsertPhi cfg label v =
    let node = case Map.lookup label (nodes cfg) of
                    Just n -> n
                    Nothing -> error $ "Label " ++ show label ++ " not found in nodes map"
    in
    case Map.lookup v (defs cfg) of
        Just s -> Set.member label s ||
            (let idomNode = idom node
                in ((idomNode /= "") && needToInsertPhi cfg idomNode v))
        Nothing -> False
-- Rename Variables

type RenameMonad a = (State Int) a

renameVariables :: CFG -> CFG
renameVariables cfg =
    let initialState = 0  -- Initial state for the monad
        updatedNodes = evalState (foldM (renameVariablesLoop cfg) (nodes cfg) (node_order cfg)) initialState
        updatedNodes2 = evalState (foldM (renameVariablesLoop2 cfg) updatedNodes (node_order cfg)) initialState
    in cfg { nodes = updatedNodes2 }

-- Rename variables loccaly in each node
renameVariablesLoop :: CFG -> Map.Map Label Node -> Label -> RenameMonad (Map.Map Label Node)
renameVariablesLoop cfg nodes label =
    let node = case Map.lookup label nodes of
                    Just n -> n
                    Nothing -> error $ "Label " ++ show label ++ " not found in nodes map"
    in do
        newNode <- renameVarsInsideNode (varTypes cfg) node
        return $ Map.insert label newNode nodes

-- Rename variables in phi functions and inerit varaible names form parents in dominator tree
renameVariablesLoop2 :: CFG -> Map.Map Label Node -> Label -> RenameMonad (Map.Map Label Node)
renameVariablesLoop2 cfg nodes label =
    let node = case Map.lookup label nodes of
                    Just n -> n
                    Nothing -> error $ "Label " ++ show label ++ " not found in nodes map"
    in do
        newNode <- renameVarsInsideNode2 (varTypes cfg) nodes node
        return $ Map.insert label newNode nodes

renameVarsInsideNode :: Map.Map String Type -> Node -> RenameMonad Node
renameVarsInsideNode vars node = do
    (newInstrs, renamedVars) <- foldM (renameInstr vars renameVarFS renameAssVarTmpFS) ([], Map.empty) (instrs node)
    return node { instrs = newInstrs, renamedVariables = renamedVars }

renameVarsInsideNode2 :: Map.Map String Type -> Map.Map Label Node -> Node -> RenameMonad Node
renameVarsInsideNode2 vars nodes node = do
    newInstrs <- foldM (renameInstr2 vars nodes (label node)) [] (instrs node)
    return node { instrs = newInstrs }

renameVarFS :: Map.Map String String -> Val -> RenameMonad Val
renameVarFS vars val = do
    case val of
        VLocal v -> do
            case Map.lookup v vars of
                Just t -> do
                    return $ VLocal t
                Nothing -> return val
        v -> return v

renameAssVarTmpFS :: Map.Map String Type -> Map.Map String String -> Tmp -> RenameMonad (Tmp, Map.Map String String)
renameAssVarTmpFS vars newVars v = do
    case Map.lookup v vars of
        Just _ -> do
            next <- get
            put (next + 1)
            let newName = v ++ "_" ++ show next
            return (newName, Map.insert v newName newVars)
        Nothing -> return (v, newVars)

renameVarSFS :: Map.Map Label Node -> Label -> Map.Map String String -> Val -> RenameMonad Val
renameVarSFS nodes node _ = renameVarSS nodes node

renameVarPhi :: Map.Map Label Node -> Label -> Val -> RenameMonad Val
renameVarPhi nodes node val = do
    case val of
        VLocal v -> do
            let currentNode = case Map.lookup node nodes of
                                Just n -> n
                                Nothing -> error $ "Node " ++ show node ++ " not found in nodes map"
                renamedVars = renamedVariables currentNode
            case Map.lookup v renamedVars of
                Just t -> return $ VLocal t
                Nothing -> do
                    let idomNode = idom currentNode
                    if idomNode == ""
                    then return val
                    else renameVarPhi nodes idomNode val
        _ -> return val

renameVarSS :: Map.Map Label Node -> Label -> Val -> RenameMonad Val
renameVarSS nodes node val = do
    case val of
        VLocal v -> do
            let currentNode = case Map.lookup node nodes of
                                Just n -> n
                                Nothing -> error $ "Node " ++ show node ++ " not found in nodes map"
                idomNode = idom currentNode
            if idomNode == ""
            then return val
            else do
                let parentNode = case Map.lookup idomNode nodes of
                                    Just n -> n
                                    Nothing -> error $ "Node " ++ show idomNode ++ " not found in nodes map"
                    renamedVars = renamedVariables parentNode
                case Map.lookup v renamedVars of
                    Just t -> return $ VLocal t
                    Nothing -> renameVarSS nodes idomNode val
        _ -> return val

renameAssVarTmpSS :: Map.Map String Type -> Map.Map String String -> Tmp -> RenameMonad (Tmp, Map.Map String String)
renameAssVarTmpSS vars newVars v = return (v, newVars)

renamePhi :: Map.Map Label Node -> [(Val, Label)] -> RenameMonad [(Val, Label)]
renamePhi nodes = mapM renameEntry
  where
    renameEntry (val, lbl) = do
        renamedVal <- renameVarPhi nodes lbl val
        return (renamedVal, lbl)

renameInstr2 :: Map.Map String Type -> Map.Map Label Node -> Label -> [Instr] -> Instr -> RenameMonad [Instr]
renameInstr2 vars nodes node instrs instr =
    case instr of
        Iphi r t vs -> do
            newVs <- renamePhi nodes vs
            return $ instrs ++ [Iphi r t newVs]
        instr -> do
            newInstr <- renameInstr vars (renameVarSFS nodes node) renameAssVarTmpSS (instrs, Map.empty) instr
            return $ fst newInstr

renameInstr :: Map.Map String Type -> (Map.Map String String -> Val -> RenameMonad Val) -> (Map.Map String Type -> Map.Map String String -> Tmp -> RenameMonad (Tmp, Map.Map String String)) -> ([Instr], Map.Map String String) -> Instr -> RenameMonad ([Instr], Map.Map String String)
renameInstr vars renameVar renameAssVarTmp (instrs, renamedVars) instr =
    case instr of
        Iret t n -> do
            newN <- renameVar renamedVars n
            return (instrs ++ [Iret t newN], renamedVars)
        Icall r t f as -> do
            newAs <- mapM (\(t, v) -> renameVar renamedVars v >>= \newV -> return (t, newV)) as
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Icall newR t f newAs], newVars)
        Istore t l v -> do
            newV <- renameVar renamedVars v
            return (instrs ++ [Istore t l newV], renamedVars)
        Ibinop op r t v1 v2 -> do
            newV1 <- renameVar renamedVars v1
            newV2 <- renameVar renamedVars v2
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Ibinop op newR t newV1 newV2], newVars)
        Icmp op r t v1 v2 -> do
            newV1 <- renameVar renamedVars v1
            newV2 <- renameVar renamedVars v2
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Icmp op newR t newV1 newV2], newVars)
        Imod r t v1 v2 -> do
            newV1 <- renameVar renamedVars v1
            newV2 <- renameVar renamedVars v2
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Imod newR t newV1 newV2], newVars)
        Ibr v l1 l2 -> do
            newV <- renameVar renamedVars v
            return (instrs ++ [Ibr newV l1 l2], renamedVars)
        Iphi r t vs -> do
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Iphi newR t vs], newVars)
        Ialloc r t -> do
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Ialloc newR t], newVars)
        Iload r t v -> do
            newV <- renameVar renamedVars v
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Iload newR t newV], newVars)
        Igetptr r t v as -> do
            newV <- renameVar renamedVars v
            newAs <- mapM (\(t, v) -> renameVar renamedVars v >>= \newV -> return (t, newV)) as
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Igetptr newR t newV newAs], newVars)
        Ibitcast r t v t' -> do
            newV <- renameVar renamedVars v
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Ibitcast newR t newV t'], newVars)
        Iptrtoint r t v t' -> do
            newV <- renameVar renamedVars v
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Iptrtoint newR t newV t'], newVars)
        Iinttoptr r t v t' -> do
            newV <- renameVar renamedVars v
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Iinttoptr newR t newV t'], newVars)
        Iassing r t v -> do
            newV <- renameVar renamedVars v
            (newR, newVars) <- renameAssVarTmp vars renamedVars r
            return (instrs ++ [Iassing newR t newV], newVars)
        instr -> return (instrs ++ [instr], renamedVars)

-- Optimalisations of SSA form

-- Copy propagation
optimiseCopyPropagation :: CFG -> CFG
optimiseCopyPropagation cfg =
    let updatedNodes = optimiseCopyPropagationLoop (nodes cfg)
    in cfg { nodes = updatedNodes }

optimiseCopyPropagationLoop :: Map.Map Label Node -> Map.Map Label Node
optimiseCopyPropagationLoop nodes =
  let nodesList = Map.elems nodes
      toOptimiseList = foldl checkNode [] nodesList
  in if null toOptimiseList then nodes
  else optimiseCopyPropagationLoop (foldl (\nodes (label, from, to) ->
        optimiseCopyPropagationBlock from to (resetVisited nodes) label)
        nodes toOptimiseList)
  where
    checkNode :: [(Label, Val, Val)] -> Node -> [(Label, Val, Val)]
    checkNode list node =
        foldl (\acc instr ->
                case instr of
                    Iassing r t v ->
                        if null acc
                            then [(label node, VLocal r, v)]
                        else acc
                    _ -> acc
             ) list (instrs node)
    resetVisited :: Map.Map Label Node -> Map.Map Label Node
    resetVisited = Map.map (\n -> n { visited = False })

optimiseCopyPropagationBlock ::  Val -> Val -> Map.Map Label Node -> Label -> Map.Map Label Node
optimiseCopyPropagationBlock from to nodes label =
    let node = case Map.lookup label nodes of
                    Just n -> n
                    Nothing -> error $ "Label " ++ show label ++ " not found in nodes map"
    in if visited node then nodes
    else
    let newInstrs = map (optimiseCopyPropagationInstr from to) (instrs node)
        filteredInstrs = filter (\instr -> case instr of
                                            Iempty -> False
                                            _ -> True) newInstrs
        newNodes = Map.adjust (\n -> n { instrs = filteredInstrs, visited = True }) label nodes
    in foldl (optimiseCopyPropagationBlock from to) newNodes (children node)

optimiseCopyPropagationInstr :: Val -> Val -> Instr -> Instr
optimiseCopyPropagationInstr from to instr =
    case instr of
        Iret t n -> Iret t (optimiseCopyPropagationVal from to n)
        Icall r t f as -> Icall r t f
            (map (Data.Bifunctor.second (optimiseCopyPropagationVal from to)) as)
        Istore t l v -> Istore t (optimiseCopyPropagationLoc from to l) (optimiseCopyPropagationVal from to v)
        Ibinop op r t v1 v2 -> Ibinop op r t
            (optimiseCopyPropagationVal from to v1) (optimiseCopyPropagationVal from to v2)
        Icmp op r t v1 v2 -> Icmp op r t
            (optimiseCopyPropagationVal from to v1) (optimiseCopyPropagationVal from to v2)
        Imod r t v1 v2 -> Imod r t
            (optimiseCopyPropagationVal from to v1) (optimiseCopyPropagationVal from to v2)
        Ibr v l1 l2 -> Ibr (optimiseCopyPropagationVal from to v)
            l1 l2
        Iphi r t vs -> Iphi r t
            (map (Data.Bifunctor.first (optimiseCopyPropagationVal from to)) vs)
        Ialloc r t -> Ialloc r t
        Iload r t v -> Iload r t (optimiseCopyPropagationVal from to v)
        Igetptr r t v as -> Igetptr r t
            (optimiseCopyPropagationVal from to v)
            (map (Data.Bifunctor.second (optimiseCopyPropagationVal from to)) as)
        Ibitcast r t v t' ->
            Ibitcast r t (optimiseCopyPropagationVal from to v) t'
        Iptrtoint r t v t' -> do
            Iptrtoint r t (optimiseCopyPropagationVal from to v) t'
        Iinttoptr r t v t' -> do
            Iinttoptr r t (optimiseCopyPropagationVal from to v) t'
        Iassing r t v -> do
            if VLocal r == from && v == to then Iempty
            else Iassing r t (optimiseCopyPropagationVal from to v)
        instr -> instr


optimiseCopyPropagationVal :: Val -> Val -> Val -> Val
optimiseCopyPropagationVal from to act =
    if from == act then to else act

optimiseCopyPropagationLoc :: Val -> Val -> Loc -> Loc
optimiseCopyPropagationLoc from to act =
    let from_tmp = case from of
                    VLocal v -> v
                    _ -> ""
        to_tmp = case to of
                    VLocal v -> v
                    _ -> ""
    in if from_tmp == act then to_tmp else act

-- Global Common Subexpression Elimination

eliminateSubExp :: CFG -> CFG
eliminateSubExp cfg =
    let labels = node_order cfg
        updatedNodes = eliminateSubExpLoop labels (nodes cfg)
    in cfg { nodes = updatedNodes }

eliminateSubExpLoop :: [Label] -> Map.Map Label Node -> Map.Map Label Node
eliminateSubExpLoop labels nodes =
    let newNodes = eliminateSubExpAll labels nodes
        newNodes' = optimiseCopyPropagationLoop newNodes
    in if all (\label -> instrs (nodes Map.! label) == instrs (newNodes' Map.! label)) labels
       then newNodes
       else eliminateSubExpLoop labels newNodes'

eliminateSubExpAll :: [Label] -> Map.Map Label Node -> Map.Map Label Node
eliminateSubExpAll labels nodes =
    foldl (\acc label ->
            let node = case Map.lookup label acc of
                            Just n -> n
                            Nothing -> error $ "Label " ++ show label ++ " not found in nodes map"
            in foldl (
                \acc instr -> eliminateSubExpBlock True instr acc label
            ) acc (instrs node)
        ) nodes labels

eliminateSubExpBlock :: Bool -> Instr -> Map.Map Label Node -> Label -> Map.Map Label Node
eliminateSubExpBlock firstTime instr nodes label =
    let node = case Map.lookup label nodes of
                    Just n -> n
                    Nothing -> error $ "Label " ++ show label ++ " not found in nodes map"
        (firstHalf, secondHalf) = if firstTime then break (== instr) (instrs node)
                                  else ([], instrs node)
        newInstrs = map (eliminateSubExpInstr instr) secondHalf
        newNodes = Map.adjust (\n -> n { instrs = firstHalf ++ newInstrs}) label nodes
    in foldl (eliminateSubExpBlock False instr) newNodes (childrenDominated node)

eliminateSubExpInstr :: Instr -> Instr -> Instr
eliminateSubExpInstr instr2 instr1 =
    if instr1 == instr2 then instr1
    else
    case (instr1, instr2) of
        (Ibinop op1 r1 t1 v11 v12, Ibinop op2 r2 t2 v21 v22) ->
            case (op1, op2) of
                (Sub, Sub) -> if t1 == t2 && v11 == v21 && v12 == v22
                    then Iassing r1 t1 (VLocal r2) else instr1
                (Div, Div) -> if t1 == t2 && v11 == v21 && v12 == v22
                    then Iassing r1 t1 (VLocal r2) else instr1
                (_, _) ->
                    if t1 == t2 && op1 == op2 && ((v11 == v21 && v12 == v22) || (v11 == v22 && v12 == v21))
                            then Iassing r1 t1 (VLocal r2) else instr1
        (Icmp op1 r1 t1 v11 v12, Icmp op2 r2 t2 v21 v22) ->
            case (op1, op2) of
                (EQU, EQU) -> if t1 == t2 && ((v11 == v21 && v12 == v22) || (v11 == v22 && v12 == v21))
                    then Iassing r1 t1 (VLocal r2) else instr1
                (NE, NE) -> if t1 == t2 && ((v11 == v21 && v12 == v22) || (v11 == v22 && v12 == v21))
                    then Iassing r1 t1 (VLocal r2) else instr1
                (_, _) -> if t1 == t2 && op1 == op2 && v11 == v21 && v12 == v22
                    then Iassing r1 t1 (VLocal r2) else instr1
        (Imod r1 t1 v11 v12, Imod r2 t2 v21 v22) -> if t1 == t2 && v11 == v21 && v12 == v22
            then Iassing r1 t1 (VLocal r2) else instr1
        (Iphi r1 t1 vs1, Iphi r2 t2 vs2) -> if t1 == t2 && vs1 == vs2
            then Iassing r1 t1 (VLocal r2) else instr1
        (Igetptr r1 t1 v1 as1, Igetptr r2 t2 v2 as2) -> if t1 == t2 && v1 == v2 && as1 == as2
            then Iassing r1 t1 (VLocal r2) else instr1
        (Ibitcast r1 t1 v1 t1', Ibitcast r2 t2 v2 t2') -> if t1 == t2 && v1 == v2 && t1' == t2'
            then Iassing r1 t1 (VLocal r2) else instr1
        (Iptrtoint r1 t1 v1 t1', Iptrtoint r2 t2 v2 t2') -> if t1 == t2 && v1 == v2 && t1' == t2'
            then Iassing r1 t1 (VLocal r2) else instr1
        (Iinttoptr r1 t1 v1 t1', Iinttoptr r2 t2 v2 t2') -> if t1 == t2 && v1 == v2 && t1' == t2'
            then Iassing r1 t1 (VLocal r2) else instr1
        _ -> instr1
