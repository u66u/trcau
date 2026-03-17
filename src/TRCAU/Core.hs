{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StrictData #-}

module TRCAU.Core
  ( FrameId (..),
    TraceId (..),
    VarId (..),
    AnchorPolicy (..),
    Score (..),
    Symbols,
    buildSymbols,
    lookupFrameId,
    renderFrameId,
    TraceStore,
    buildTraceStore,
    traceCount,
    traceSlice,
    renderTraceVec,
    SlotPat (..),
    FlatAU (..),
    emptyFlatAU,
    buildFlatAU,
    insertFlatAU,
    correlationClassesFlat,
    specificityFlat,
    varName,
    histogramIds,
    FrameOcc,
    frameBits,
    frameCount,
    activeFrameIds,
    buildFrameOcc,
    detectUbiquitous,
    Config (..),
    defaultConfig,
    checkConfig,
    Cluster (..),
    Analysis (..),
    runAnalysis,
  )
where

import Control.Monad (forM_)
import Control.Monad.ST (runST)
import Data.Bits
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl', intercalate, maximumBy, sortBy)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import qualified Data.Set as S
import qualified Data.Vector as B
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word64)
import TRCAU.Bitvec

newtype FrameId = FrameId {unFrameId :: Int}
  deriving (Eq, Ord, Show, Enum)

newtype TraceId = TraceId {unTraceId :: Int}
  deriving (Eq, Ord, Show, Enum)

newtype VarId = VarId {unVarId :: Int}
  deriving (Eq, Ord, Show, Enum)

data AnchorPolicy
  = FirstOccurrence
  | LastOccurrence
  deriving (Eq, Ord, Show)

data Score = Score
  { scCover :: !Int,
    scCohesion :: !Int,
    scGlobal :: !Int,
    scLeafDist :: !Int
  }
  deriving (Eq, Show)

instance Ord Score where
  compare a b =
    case compare (scCover a) (scCover b) of
      EQ ->
        case compare (scCohesion a) (scCohesion b) of
          EQ ->
            case compare (scGlobal b) (scGlobal a) of
              EQ -> compare (scLeafDist b) (scLeafDist a)
              other -> other
          other -> other
      other -> other

padFrameId :: FrameId
padFrameId = FrameId 0

pad :: String
pad = "<pad>"

data Symbols = Symbols
  { symToId :: !(M.Map String FrameId),
    symNames :: !(B.Vector String)
  }

buildSymbols :: [[String]] -> Symbols
buildSymbols traces =
  let raw = S.toAscList (S.fromList (concat traces))
      names = pad : filter (/= pad) raw
   in Symbols
        { symToId = M.fromList (zip names [FrameId i | i <- [0 :: Int ..]]),
          symNames = B.fromList names
        }

lookupFrameId :: Symbols -> String -> FrameId
lookupFrameId syms name =
  case M.lookup name (symToId syms) of
    Just fid -> fid
    Nothing -> error ("unknown frame: " ++ name)

renderFrameId :: Symbols -> FrameId -> String
renderFrameId syms (FrameId fid)
  | fid >= 0 && fid < B.length (symNames syms) = symNames syms B.! fid
  | otherwise = "<#" ++ show fid ++ ">"

data TraceStore = TraceStore
  { tsSymbols :: !Symbols,
    tsPool :: !(U.Vector Int),
    tsStart :: !(U.Vector Int),
    tsLen :: !(U.Vector Int),
    tsCount :: !Int
  }

buildTraceStore :: Symbols -> [[String]] -> TraceStore
buildTraceStore syms traces =
  let rows = map (map (unFrameId . lookupFrameId syms)) traces
      lens = map length rows
      starts = init (scanl (+) 0 lens)
      pool = concat rows
   in TraceStore
        { tsSymbols = syms,
          tsPool = U.fromList pool,
          tsStart = U.fromList starts,
          tsLen = U.fromList lens,
          tsCount = length rows
        }

traceCount :: TraceStore -> Int
traceCount = tsCount

traceSlice :: TraceStore -> TraceId -> U.Vector Int
traceSlice TraceStore {..} (TraceId tid) =
  let s = tsStart U.! tid
      l = tsLen U.! tid
   in U.slice s l tsPool

renderTraceVec :: Symbols -> U.Vector Int -> String
renderTraceVec syms tr =
  intercalate " -> " [renderFrameId syms (FrameId fid) | fid <- U.toList tr]

allEqual :: (Eq a) => [a] -> Bool
allEqual [] = True
allEqual (x : xs) = all (== x) xs

data SlotPat
  = SlotConst !FrameId
  | SlotVar !VarId
  deriving (Eq, Ord, Show)

data FlatAU = FlatAU
  { faWidth :: !Int,
    faCount :: !Int,
    faSlots :: !(B.Vector SlotPat),
    faVarCols :: !(IM.IntMap [FrameId]), -- newest first
    faNextVar :: !VarId
  }

emptyFlatAU :: Int -> FlatAU
emptyFlatAU width =
  FlatAU
    { faWidth = width,
      faCount = 0,
      faSlots = B.replicate width (SlotConst padFrameId),
      faVarCols = IM.empty,
      faNextVar = VarId 0
    }

buildFlatAU :: Int -> [U.Vector Int] -> FlatAU
buildFlatAU width = foldl' (flip insertFlatAU) (emptyFlatAU width)

insertFlatAU :: U.Vector Int -> FlatAU -> FlatAU
insertFlatAU row st@FlatAU {..}
  | U.length row /= faWidth = error "insertFlatAU: width mismatch"
  | faCount == 0 = seedFlatAU row st
  | otherwise = growFlatAU row st

seedFlatAU :: U.Vector Int -> FlatAU -> FlatAU
seedFlatAU row st =
  st
    { faCount = 1,
      faSlots = B.generate (faWidth st) (\i -> SlotConst (FrameId (row U.! i)))
    }

growFlatAU :: U.Vector Int -> FlatAU -> FlatAU
growFlatAU row FlatAU {..} =
  let varPos = collectVarPositions faSlots
      constKeep = collectConstKeeps faSlots row
      constMis = collectConstMismatches faSlots row
      (next1, slotMap1, varCols1) =
        IM.foldlWithKey' (refineExistingVar row faVarCols) (faNextVar, constKeep, IM.empty) varPos
      (next2, slotMap2, varCols2) =
        foldl' (refineConstMismatchGroup faCount) (next1, slotMap1, varCols1) (M.toList constMis)
      slots' =
        B.generate faWidth $ \i ->
          IM.findWithDefault (SlotConst padFrameId) i slotMap2
   in FlatAU
        { faWidth = faWidth,
          faCount = faCount + 1,
          faSlots = slots',
          faVarCols = varCols2,
          faNextVar = next2
        }

collectVarPositions :: B.Vector SlotPat -> IM.IntMap [Int]
collectVarPositions =
  B.ifoldl'
    ( \m pos slot ->
        case slot of
          SlotVar (VarId v) -> IM.insertWith (++) v [pos] m
          SlotConst _ -> m
    )
    IM.empty

collectConstKeeps :: B.Vector SlotPat -> U.Vector Int -> IM.IntMap SlotPat
collectConstKeeps slots row =
  B.ifoldl'
    ( \m pos slot ->
        case slot of
          SlotConst c@(FrameId fid) ->
            if row U.! pos == fid
              then IM.insert pos (SlotConst c) m
              else m
          SlotVar _ ->
            m
    )
    IM.empty
    slots

collectConstMismatches :: B.Vector SlotPat -> U.Vector Int -> M.Map (FrameId, FrameId) [Int]
collectConstMismatches slots row =
  B.ifoldl'
    ( \m pos slot ->
        case slot of
          SlotConst c@(FrameId oldF) ->
            let newF = FrameId (row U.! pos)
             in if oldF == unFrameId newF
                  then m
                  else M.insertWith (++) (c, newF) [pos] m
          SlotVar _ ->
            m
    )
    M.empty
    slots

refineExistingVar ::
  U.Vector Int -> -- row
  IM.IntMap [FrameId] -> -- old cols
  (VarId, IM.IntMap SlotPat, IM.IntMap [FrameId]) -> -- accum state
  Int -> -- old var
  [Int] -> -- positions
  (VarId, IM.IntMap SlotPat, IM.IntMap [FrameId])
refineExistingVar row oldCols (!nextV, !slotMap, !varCols) oldV posns =
  let oldVar = VarId oldV
      oldCol =
        IM.findWithDefault (error "insertFlatAU: missing old var column") oldV oldCols
      byNew =
        M.fromListWith
          (++)
          [(FrameId (row U.! pos), [pos]) | pos <- posns]
      groups =
        sortBy (\a b -> compare (minimum (snd a)) (minimum (snd b))) (M.toList byNew)
   in case groups of
        [] ->
          (nextV, slotMap, varCols)
        [(x, ps)] ->
          let slotMap' = foldl' (\m p -> IM.insert p (SlotVar oldVar) m) slotMap ps
              varCols' = IM.insert oldV (x : oldCol) varCols
           in (nextV, slotMap', varCols')
        ((x0, ps0) : rest) ->
          let slotMap0 = foldl' (\m p -> IM.insert p (SlotVar oldVar) m) slotMap ps0
              varCols0 = IM.insert oldV (x0 : oldCol) varCols
           in foldl'
                ( \(!nv, !sm, !vm) (x, ps) ->
                    let VarId v = nv
                        sm' = foldl' (\m p -> IM.insert p (SlotVar nv) m) sm ps
                        vm' = IM.insert v (x : oldCol) vm
                     in (succ nv, sm', vm')
                )
                (nextV, slotMap0, varCols0)
                rest

refineConstMismatchGroup ::
  Int -> -- old count
  (VarId, IM.IntMap SlotPat, IM.IntMap [FrameId]) -> -- accum state
  ((FrameId, FrameId), [Int]) -> -- mismatch group
  (VarId, IM.IntMap SlotPat, IM.IntMap [FrameId])
refineConstMismatchGroup oldCount (!nextV, !slotMap, !varCols) ((oldF, newF), posns) =
  let VarId v = nextV
      witness = newF : replicate oldCount oldF
      slotMap' = foldl' (\m p -> IM.insert p (SlotVar nextV) m) slotMap posns
      varCols' = IM.insert v witness varCols
   in (succ nextV, slotMap', varCols')

varName :: VarId -> String
varName (VarId v) = "$V" ++ show v

histogramIds :: Symbols -> [FrameId] -> M.Map String Int
histogramIds syms =
  foldl' (\m fid -> M.insertWith (+) (renderFrameId syms fid) 1 m) M.empty

signatureIds :: [FrameId] -> [Int]
signatureIds = go IM.empty 0 []
  where
    go !_ !_ acc [] = reverse acc
    go !m !next acc (x : xs) =
      case IM.lookup (unFrameId x) m of
        Just i -> go m next (i : acc) xs
        Nothing ->
          let m' = IM.insert (unFrameId x) next m
           in go m' (next + 1) (next : acc) xs

correlationClassesFlat :: FlatAU -> [[VarId]]
correlationClassesFlat FlatAU {..} =
  M.elems $
    M.fromListWith
      (++)
      [ (signatureIds col, [VarId v])
        | (v, col) <- IM.toList faVarCols
      ]

specificityFlat :: FlatAU -> Int
specificityFlat FlatAU {..}
  | faWidth == 0 = 0
  | otherwise =
      let concrete =
            length
              [ ()
                | SlotConst fid <- B.toList faSlots,
                  fid /= padFrameId
              ]
       in 100 * concrete `quot` faWidth

type SlotCounts = B.Vector (IM.IntMap Int)

buildSlotCounts :: Int -> [U.Vector Int] -> SlotCounts
buildSlotCounts width =
  foldl' add (B.replicate width IM.empty)
  where
    add cols win =
      B.imap (\i m -> IM.insertWith (+) (win U.! i) 1 m) cols

slotCohesion :: Int -> SlotCounts -> Int
slotCohesion center counts =
  sum
    [ maximum (0 : [n | (fid, n) <- IM.toList m, fid /= unFrameId padFrameId])
      | (pos, m) <- zip [0 ..] (B.toList counts),
        pos /= center
    ]

data FrameOcc = FrameOcc
  { foTraceCount :: !Int,
    foFrameCount :: !Int,
    foWordsPer :: !Int,
    foRows :: !(U.Vector Word64)
  }

frameBits :: FrameOcc -> FrameId -> BitVec
frameBits FrameOcc {..} (FrameId fid) =
  let s = fid * foWordsPer
   in fromWordsBV foTraceCount (U.slice s foWordsPer foRows)

frameCount :: FrameOcc -> FrameId -> Int
frameCount occ fid = countBV (frameBits occ fid)

activeFrameIds :: FrameOcc -> [FrameId]
activeFrameIds occ =
  [ FrameId fid
    | fid <- [0 .. foFrameCount occ - 1],
      frameCount occ (FrameId fid) > 0
  ]

buildFrameOcc :: TraceStore -> FrameOcc
buildFrameOcc store@TraceStore {..} =
  let ntr = tsCount
      nfr = B.length (symNames tsSymbols)
      wp = let w n | n <= 0 = 0 | otherwise = (n + 63) `quot` 64 in w ntr
      rows = runST $ do
        mv <- UM.replicate (nfr * wp) 0
        forM_ [0 .. ntr - 1] $ \tid -> do
          let tr = traceSlice store (TraceId tid)
              w = tid `quot` 64
              b = bit (tid .&. 63) :: Word64
          forM_ [0 .. U.length tr - 1] $ \i -> do
            let fid = tr U.! i
                ix = fid * wp + w
            old <- UM.read mv ix
            UM.write mv ix (old .|. b)
        U.freeze mv
   in FrameOcc
        { foTraceCount = ntr,
          foFrameCount = nfr,
          foWordsPer = wp,
          foRows = rows
        }

detectUbiquitous :: Double -> FrameOcc -> IS.IntSet
detectUbiquitous pct occ
  | foTraceCount occ < 4 = IS.empty
  | otherwise =
      IS.fromList
        [ unFrameId fid
          | fid <- activeFrameIds occ,
            let c = fromIntegral (frameCount occ fid) :: Double
                n = fromIntegral (foTraceCount occ) :: Double,
            c / n >= pct
        ]

anchorIndex ::
  AnchorPolicy -> -- policy
  FrameId -> -- anchor id
  U.Vector Int -> -- trace row
  Maybe Int
anchorIndex FirstOccurrence fid =
  U.ifoldl' (\acc i x -> if x == unFrameId fid then acc <|> Just i else acc) Nothing
  where
    (<|>) Nothing y = y
    (<|>) x _ = x
anchorIndex LastOccurrence fid =
  U.ifoldl' (\acc i x -> if x == unFrameId fid then Just i else acc) Nothing

windowAround ::
  AnchorPolicy -> -- policy
  Int -> -- radius
  FrameId -> -- anchor id
  U.Vector Int -> -- trace row
  U.Vector Int
windowAround policy radius anchor tr =
  case anchorIndex policy anchor tr of
    Nothing ->
      U.replicate width (unFrameId padFrameId)
    Just center ->
      U.generate width $ \k ->
        let pos = center - radius + k
         in if pos < 0 || pos >= U.length tr
              then unFrameId padFrameId
              else tr U.! pos
  where
    width = 2 * radius + 1

data Config = Config
  { cfgAnchorPolicy :: !AnchorPolicy,
    cfgRadius :: !Int,
    cfgMinCluster :: !Int,
    cfgUbiquityPct :: !Double,
    cfgMaxAnchorPct :: !Double,
    cfgExplicitInfra :: !(S.Set String),
    cfgShowWindows :: !Int
  }

defaultConfig :: Config
defaultConfig =
  Config
    { cfgAnchorPolicy = LastOccurrence,
      cfgRadius = 2,
      cfgMinCluster = 2,
      cfgUbiquityPct = 0.85,
      cfgMaxAnchorPct = 0.80,
      cfgExplicitInfra =
        S.fromList
          [ "main",
            "__libc_start_main",
            "_start",
            "capture_trace_block",
            "run_mode"
          ],
      cfgShowWindows = 5
    }

checkConfig :: Config -> Config
checkConfig cfg
  | cfgRadius cfg < 0 = error "cfgRadius must be >= 0"
  | cfgMinCluster cfg < 1 = error "cfgMinCluster must be >= 1"
  | cfgUbiquityPct cfg < 0 || cfgUbiquityPct cfg > 1 = error "cfgUbiquityPct must be in [0,1]"
  | cfgMaxAnchorPct cfg <= 0 || cfgMaxAnchorPct cfg > 1 = error "cfgMaxAnchorPct must be in (0,1]"
  | otherwise = cfg

data Candidate = Candidate
  { caAnchor :: !FrameId,
    caCover :: !BitVec,
    caGlobal :: !Int,
    caLeafDist :: !Int,
    caWindows :: ![U.Vector Int],
    caCohesion :: !Int,
    caFlat :: !FlatAU
  }

candidateScore :: Candidate -> Score
candidateScore Candidate {..} =
  Score
    { scCover = countBV caCover,
      scCohesion = caCohesion,
      scGlobal = caGlobal,
      scLeafDist = caLeafDist
    }

leafDistance ::
  AnchorPolicy -> -- policy
  TraceStore -> -- store
  FrameId -> -- anchor id
  TraceId -> -- trace id
  Int
leafDistance policy store fid tid =
  case anchorIndex policy fid (traceSlice store tid) of
    Nothing -> maxBound `quot` 4
    Just idx ->
      let tr = traceSlice store tid
       in U.length tr - 1 - idx

buildCandidate ::
  Config -> -- config
  TraceStore -> -- store
  FrameOcc -> -- occ stats
  BitVec -> -- uncovered
  FrameId -> -- anchor id
  Candidate
buildCandidate cfg store occ uncovered fid =
  let globalBits = frameBits occ fid
      cover = andBV globalBits uncovered
      tids = map TraceId (toListBV cover)
      wins = map (windowAround (cfgAnchorPolicy cfg) (cfgRadius cfg) fid . traceSlice store) tids
      width = 2 * cfgRadius cfg + 1
      slotCounts = buildSlotCounts width wins
      cohesion = slotCohesion (cfgRadius cfg) slotCounts
      flat = buildFlatAU width wins
      leafAvg
        | null tids = maxBound `quot` 4
        | otherwise = sum (map (leafDistance (cfgAnchorPolicy cfg) store fid) tids) `quot` length tids
   in Candidate
        { caAnchor = fid,
          caCover = cover,
          caGlobal = countBV globalBits,
          caLeafDist = leafAvg,
          caWindows = wins,
          caCohesion = cohesion,
          caFlat = flat
        }

data Cluster = Cluster
  { clAnchor :: !FrameId,
    clMembers :: !BitVec,
    clWindows :: ![U.Vector Int],
    clCohesion :: !Int,
    clFlatAU :: !FlatAU
  }

data Analysis = Analysis
  { anConfig :: !Config,
    anSymbols :: !Symbols,
    anStore :: !TraceStore,
    anRawOcc :: !FrameOcc,
    anInfraIds :: !IS.IntSet,
    anClusters :: ![Cluster],
    anOrphans :: !BitVec
  }

selectClusters ::
  Config -> -- config
  TraceStore -> -- store
  FrameOcc -> -- occ stats
  [FrameId] -> -- anchors
  [Cluster]
selectClusters cfg store occ anchors = go (fullBV (traceCount store))
  where
    cap =
      max
        (cfgMinCluster cfg)
        (floor (cfgMaxAnchorPct cfg * fromIntegral (traceCount store)))

    go uncovered
      | nullBV uncovered = []
      | otherwise =
          case bestCandidate uncovered of
            Nothing -> []
            Just cand ->
              let cl =
                    Cluster
                      { clAnchor = caAnchor cand,
                        clMembers = caCover cand,
                        clWindows = caWindows cand,
                        clCohesion = caCohesion cand,
                        clFlatAU = caFlat cand
                      }
               in cl : go (diffBV uncovered (caCover cand))

    bestCandidate uncovered =
      case candidates of
        [] -> Nothing
        xs -> Just (maximumBy (comparing candidateScore) xs)
      where
        candidates =
          [ cand
            | fid <- anchors,
              let gcount = frameCount occ fid,
              gcount <= cap,
              let cand = buildCandidate cfg store occ uncovered fid,
              countBV (caCover cand) >= cfgMinCluster cfg
          ]

runAnalysis ::
  Config -> -- config
  [[String]] -> -- traces
  Analysis
runAnalysis cfg0 traces
  | null traces = error "runAnalysis: empty trace set"
  | otherwise =
      let cfg = checkConfig cfg0
          syms = buildSymbols traces
          store = buildTraceStore syms traces
          rawOcc = buildFrameOcc store
          explicitInfraIds =
            IS.fromList
              [ unFrameId fid
                | name <- S.toList (cfgExplicitInfra cfg),
                  Just fid <- [M.lookup name (symToId syms)]
              ]
          autoInfraIds = detectUbiquitous (cfgUbiquityPct cfg) rawOcc
          infraIds = IS.union explicitInfraIds autoInfraIds
          anchors =
            [ fid
              | fid <- activeFrameIds rawOcc,
                not (IS.member (unFrameId fid) infraIds)
            ]
          clusters = selectClusters cfg store rawOcc anchors
          allBits = fullBV (traceCount store)
          covered = foldl' (\acc cl -> orBV acc (clMembers cl)) (emptyBV (traceCount store)) clusters
          orphans = diffBV allBits covered
       in Analysis
            { anConfig = cfg,
              anSymbols = syms,
              anStore = store,
              anRawOcc = rawOcc,
              anInfraIds = infraIds,
              anClusters = clusters,
              anOrphans = orphans
            }
