{-# LANGUAGE RecordWildCards #-}

module TRCAU.Print
  ( printAnalysis,
  )
where

import Control.Monad (forM_, unless, when)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (intercalate, sortBy)
import qualified Data.Map.Strict as M
import Data.Ord (Down (..), comparing)
import qualified Data.Vector as B
import qualified Data.Vector.Unboxed as U
import TRCAU.Bitvec (countBV, nullBV, toListBV)
import TRCAU.Core

bold, dim_, cyan, green, yellow, red, magenta, reset :: String
bold = "\ESC[1m"
dim_ = "\ESC[2m"
cyan = "\ESC[36m"
green = "\ESC[32m"
yellow = "\ESC[33m"
red = "\ESC[31m"
magenta = "\ESC[35m"
reset = "\ESC[0m"

paint :: String -> String -> String
paint c s = c ++ s ++ reset

padR :: Int -> String -> String
padR n s = s ++ replicate (max 0 (n - length s)) ' '

renderColors :: Symbols -> FlatAU -> String
renderColors syms FlatAU {..} =
  intercalate " -> " (map renderSlot (B.toList faSlots))
  where
    renderSlot (SlotConst fid)
      | fid == FrameId 0 = paint dim_ (renderFrameId syms fid)
      | otherwise = renderFrameId syms fid
    renderSlot (SlotVar v) =
      paint yellow (varName v)

renderWindow :: Symbols -> U.Vector Int -> String
renderWindow syms win =
  intercalate
    " -> "
    [ if fid == 0
        then paint dim_ (renderFrameId syms (FrameId fid))
        else renderFrameId syms (FrameId fid)
      | fid <- U.toList win
    ]

printSummary :: Analysis -> IO ()
printSummary Analysis {..} = do
  putStrLn (paint bold "Occurrence summary")
  putStrLn ("  reports      : " ++ show (traceCount anStore))
  putStrLn ("  raw frames   : " ++ show (length (activeFrameIds anRawOcc)))
  putStrLn ("  suppressed   : " ++ intercalate ", " [renderFrameId anSymbols (FrameId fid) | fid <- IS.toList anInfraIds])
  putStrLn ""

  let rows =
        sortBy
          (comparing (Down . snd))
          [ (fid, frameCount anRawOcc fid)
            | fid <- activeFrameIds anRawOcc
          ]

  forM_ rows $ \(fid, cnt) -> do
    let pct = if traceCount anStore == 0 then 0 else (100 * cnt) `quot` traceCount anStore
        tag = if IS.member (unFrameId fid) anInfraIds then paint dim_ " [infra]" else ""
    putStrLn $
      "  "
        ++ padR 24 (renderFrameId anSymbols fid)
        ++ padR 6 (show cnt)
        ++ padR 6 (show pct ++ "%")
        ++ show (frameBits anRawOcc fid)
        ++ tag

  putStrLn ""

printCluster :: Analysis -> Cluster -> IO ()
printCluster Analysis {..} Cluster {..} = do
  let ids = map TraceId (toListBV clMembers)
      flat = clFlatAU
      spec = specificityFlat flat
      corrCls = correlationClassesFlat flat
      corrGrps = filter ((> 1) . length) corrCls
      dof = length corrCls
      nvars = IM.size (faVarCols flat)
      denom = max 1 ((faWidth flat - 1) * max 1 (faCount flat))
      cohPct = (100 * clCohesion) `quot` denom

  putStrLn (paint bold ("cluster @" ++ renderFrameId anSymbols clAnchor))
  putStrLn ("  reports      : " ++ show ids)
  putStrLn ("  size         : " ++ show (countBV clMembers))
  putStrLn ("  specificity  : " ++ show spec ++ "%")
  putStrLn ("  cohesion     : " ++ show cohPct ++ "%")
  putStrLn ("  generalized  : " ++ renderColors anSymbols flat)

  if IM.null (faVarCols flat)
    then putStrLn ("  " ++ paint green "all windows identical")
    else do
      putStrLn "  substitutions:"
      forM_ (IM.toAscList (faVarCols flat)) $ \(v, vals) -> do
        let parts =
              [ name ++ " x" ++ show n
                | (name, n) <- M.toList (histogramIds anSymbols vals)
              ]
        putStrLn $
          "    "
            ++ paint yellow (varName (VarId v))
            ++ " := "
            ++ intercalate ", " parts

  when (nvars > 0) $ do
    putStrLn $
      "  dof         : "
        ++ show dof
        ++ "/"
        ++ show nvars
        ++ if dof < nvars then "  " ++ paint green "(correlated)" else ""

    unless (null corrGrps) $ do
      putStrLn "  correlated  :"
      forM_ corrGrps $ \grp ->
        putStrLn $
          "    "
            ++ paint magenta ("{" ++ intercalate ", " (map varName grp) ++ "}")

  putStrLn "  sample windows:"
  forM_ (zip ids (take (cfgShowWindows anConfig) clWindows)) $ \(tid, win) ->
    putStrLn ("    " ++ show tid ++ ". " ++ renderWindow anSymbols win)

  putStrLn ""

printOrphans :: Analysis -> IO ()
printOrphans Analysis {..}
  | nullBV anOrphans = pure ()
  | otherwise = do
      putStrLn (paint red "orphans")
      forM_ (map TraceId (toListBV anOrphans)) $ \tid ->
        putStrLn ("  " ++ show tid ++ ". " ++ renderTraceVec anSymbols (traceSlice anStore tid))
      putStrLn ""

printAnalysis :: Analysis -> IO ()
printAnalysis a@Analysis {..} = do
  putStrLn (paint bold "stacktrace anti-unification")
  putStrLn (paint dim_ "interned frames, packed traces, wide bitvectors, anchor windows, exact incremental flat AU")
  putStrLn ""

  putStrLn (paint cyan "reports")
  forM_ [TraceId i | i <- [0 .. traceCount anStore - 1]] $ \tid ->
    putStrLn ("  " ++ show tid ++ ". " ++ renderTraceVec anSymbols (traceSlice anStore tid))
  putStrLn ""

  printSummary a

  putStrLn (paint cyan "clusters")
  putStrLn ""
  forM_ anClusters (printCluster a)

  printOrphans a
