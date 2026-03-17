{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StrictData #-}

module TRCAU.Input
  ( InputFormat (..),
    TraceOrder (..),
    ParseOptions (..),
    defaultParseOptions,
    parseTraceInput,
    readTraceFile,
  )
where

import Data.Char (isSpace)

data InputFormat
  = AutoFormat
  | SemicolonLines
  | BlankSeparated
  deriving (Eq, Ord, Show)

data TraceOrder
  = RootToLeaf
  | LeafToRoot
  deriving (Eq, Ord, Show)

data ParseOptions = ParseOptions
  { poFormat :: !InputFormat,
    poOrder :: !TraceOrder
  }
  deriving (Eq, Ord, Show)

defaultParseOptions :: ParseOptions
defaultParseOptions =
  ParseOptions
    { poFormat = AutoFormat,
      poOrder = RootToLeaf
    }

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn c s =
  case break (== c) s of
    (a, []) -> [a]
    (a, _ : rst) -> a : splitOn c rst

isComment :: String -> Bool
isComment ('#' : _) = True
isComment _ = False

normalizeTrace :: TraceOrder -> [String] -> [String]
normalizeTrace RootToLeaf xs = xs
normalizeTrace LeafToRoot xs = reverse xs

parseSemicolonLines :: TraceOrder -> [String] -> Either String [[String]]
parseSemicolonLines order xs =
  sequence
    [ parseLine i l
      | (i, l) <- zip [1 :: Int ..] xs,
        not (null l),
        not (isComment l)
    ]
  where
    parseLine i l =
      let frames = map trim (splitOn ';' l)
       in if any null frames
            then Left ("empty frame in semicolon trace at line " ++ show i)
            else Right (normalizeTrace order frames)

parseBlankSeparated :: TraceOrder -> [String] -> Either String [[String]]
parseBlankSeparated order xs =
  let groups = go [] [] xs
      traces = filter (not . null) groups
   in if null traces
        then Left "no traces found"
        else Right (map (normalizeTrace order) traces)
  where
    go acc cur [] =
      reverse $
        if null cur then acc else reverse cur : acc
    go acc cur (l : ls)
      | isComment l = go acc cur ls
      | null l = go (if null cur then acc else reverse cur : acc) [] ls
      | otherwise = go acc (l : cur) ls

parseTraceInput :: ParseOptions -> String -> Either String [[String]]
parseTraceInput ParseOptions {..} src =
  let cleaned = map trim (lines src)
      hasSemi l = not (null l) && not (isComment l) && (';' `elem` l)
      fmt =
        case poFormat of
          AutoFormat
            | any hasSemi cleaned -> SemicolonLines
            | otherwise -> BlankSeparated
          x -> x
   in case fmt of
        SemicolonLines -> parseSemicolonLines poOrder cleaned
        BlankSeparated -> parseBlankSeparated poOrder cleaned
        AutoFormat -> error "impossible"

readTraceFile :: ParseOptions -> FilePath -> IO [[String]]
readTraceFile opts path = do
  src <- readFile path
  case parseTraceInput opts src of
    Left e -> fail e
    Right t -> pure t
