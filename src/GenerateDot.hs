module GenerateDot (generateDot) where

import Prelude
import GenerateEspresso
import PrettyPrintEspresso
import AbsEspresso ( Label )
import qualified Data.Map as Map
import System.IO

generateDot :: CodeGenState -> FilePath -> IO ()
generateDot state filePath = do
  let blocks = code state
  let labelToBlock = labelsToBlocks state
  withFile filePath WriteMode $ \h -> do
    hPutStrLn h "digraph G {"
    hPutStrLn h "node [shape=rectangle];"
    mapM_ (writeBlock h labelToBlock) (Map.elems blocks)
    hPutStrLn h "}"

writeBlock :: Handle -> Map.Map String Int -> BasicBlock -> IO ()
writeBlock h labelToBlock block = do
  let blockLabel = label block
  let blockBody = unlines $ map show (instrs block)
  hPutStrLn h $ "\"" ++ blockLabel ++ "\" [label=\"" ++ blockBody ++ "\"];"
  mapM_ (writeEdge h blockLabel) (zip (outNodes block) (edgeLabels (outNodes block)))

writeEdge :: Handle -> String -> (Label, String) -> IO ()
writeEdge h fromLabel (toLabel, edgeLabel) = do
  hPutStrLn h $ "  \"" ++ fromLabel ++ "\" -> \"" ++ toLabel ++ "\" [label=\"" ++ edgeLabel ++ "\"];"

edgeLabels :: [Label] -> [String]
edgeLabels [l] = [""]
edgeLabels [ltrue, lfalse] = ["true", "false"]
edgeLabels _ = repeat ""