module Day7 where

import Control.Monad (liftM2)
import Data.List (intercalate, intersect, uncons)
import Data.Map qualified as M
import Data.Maybe (catMaybes, fromJust, isJust, mapMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Debug.Trace (trace, traceShow)
import Text.Megaparsec (choice, many, optional)
import Text.Megaparsec.Char (char, string, upperChar)
import Text.Megaparsec.Char.Lexer as L
import Util (Parser, add2, parseOrDie)

data GpsInstruction = DistanceFrom (Int, Int) T.Text | LocatedAt (Int, Int) | Between T.Text T.Text deriving (Show, Eq, Ord)

labels :: GpsInstruction -> [T.Text]
labels (DistanceFrom _ l) = [l]
labels (LocatedAt _) = []
labels (Between l1 l2) = [l1, l2]

betweenToPair :: GpsInstruction -> (T.Text, T.Text)
betweenToPair (Between b1 b2) = (b1, b2)
betweenToPair _ = error "invalid"

distanceFromToPair :: GpsInstruction -> ((Int, Int), T.Text)
distanceFromToPair (DistanceFrom (x, y) l) = ((x, y), l)
distanceFromToPair _ = error "invalid"

distinct :: (Ord a) => [a] -> [a]
distinct = S.toList . S.fromList

renameInInstruction :: T.Text -> T.Text -> GpsInstruction -> GpsInstruction
renameInInstruction l1 l2 instr =
  case instr of
    DistanceFrom (x, y) l -> if l == l1 then DistanceFrom (x, y) l2 else instr
    LocatedAt _ -> instr
    Between l l' -> let (a, b) = (if l == l1 then l2 else l, if l' == l1 then l2 else l') in Between (min a b) (max a b)

renameInstruction :: M.Map T.Text T.Text -> GpsInstruction -> GpsInstruction
renameInstruction m instr =
  foldl' (\instr' (l1, l2) -> renameInInstruction l1 l2 instr') instr (M.toList m)

locationName :: Parser T.Text
locationName = T.pack <$> many upperChar

gpsCoord :: Parser Int
gpsCoord = do
  s <- optional (choice [char '+', char '-'])
  n <- L.decimal
  pure $
    ( if
        | s == Just '+' -> n
        | s == Just '-' -> (-n)
        | otherwise -> n
    )

locatedAtInstruction :: Parser GpsInstruction
locatedAtInstruction = do
  _ <- string " is at "
  x <- gpsCoord
  _ <- char ','
  y <- gpsCoord
  pure $ LocatedAt (x, y)

betweenInstruction :: Parser GpsInstruction
betweenInstruction =
  do
    _ <- string " is between "
    a <- locationName
    _ <- string " and "
    b <- locationName
    pure $ Between (min a b) (max a b)

distanceFromInstruction :: Parser GpsInstruction
distanceFromInstruction =
  do
    _ <- string " is "
    x <- gpsCoord
    _ <- char ','
    y <- gpsCoord
    _ <- string " from "
    a <- locationName
    pure $ DistanceFrom (x, y) a

gpsInstruction :: Parser (T.Text, GpsInstruction)
gpsInstruction =
  (,)
    <$> locationName
    <*> choice
      [ locatedAtInstruction,
        betweenInstruction,
        distanceFromInstruction
      ]

-- | parsing
-- >>> parseOrDie locationName "SHOVEL"
-- "SHOVEL"
-- >>> map (parseOrDie gpsInstruction) (T.splitOn "\n" ("A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"))
-- [("A",LocatedAt (10606,13707)),("B",DistanceFrom (17,-161) "A"),("C",DistanceFrom (-91,60) "D"),("E",LocatedAt (10379,13888)),("G",DistanceFrom (0,0) "H"),("SHOVEL",Between "F" "C"),("F",LocatedAt (9960,13817)),("D",Between "E" "B")]

-- I suppose our approach will be dfs / toposort

type GpsMap = M.Map T.Text [GpsInstruction]

parseInput :: T.Text -> GpsMap
parseInput t =
  M.fromListWith (++) $
    (\(l, i) -> (l, [i]))
      <$> map
        (parseOrDie gpsInstruction)
        (T.splitOn "\n" t)

instructionsMentioning :: T.Text -> GpsMap -> [(T.Text, [GpsInstruction])]
instructionsMentioning l m =
  ( case M.lookup l m of
      Just instrs -> [(l, instrs)]
      Nothing -> []
  )
    ++ [ (k, a)
       | (k, l') <- (M.assocs m),
         let a =
               filter
                 ( \case
                     Between l1 l2 -> l == l1 || l == l2
                     DistanceFrom _ l1 -> l == l1
                     _ -> False
                 )
                 l',
         length a > 0
       ]

locateInstruction :: GpsMap -> LocationMap -> GpsInstruction -> Maybe (Int, Int)
locateInstruction m lm instr =
  case instr of
    LocatedAt (x, y) -> Just (x, y)
    Between l1 l2 -> do
      (x, y) <- (liftM2 add2) (locate m lm l1) (locate m lm l2)
      pure $ (x `div` 2, y `div` 2)
    DistanceFrom (dx, dy) l' -> do
      (x, y) <- locate m lm l'
      pure $ add2 (x, y) (dx, dy)

locatedAt :: [GpsInstruction] -> Maybe (Int, Int)
locatedAt [] = Nothing
locatedAt (LocatedAt coord : _) = Just coord
locatedAt (_ : xs) = locatedAt xs

distanceFrom :: [GpsInstruction] -> Maybe ((Int, Int), T.Text)
distanceFrom [] = Nothing
distanceFrom (DistanceFrom coord l : _) = Just (coord, l)
distanceFrom (_ : xs) = distanceFrom xs

between :: [GpsInstruction] -> Maybe (T.Text, T.Text)
between [] = Nothing
between (Between l1 l2 : _) = Just (l1, l2)
between (_ : xs) = between xs

locate :: GpsMap -> LocationMap -> T.Text -> Maybe (Int, Int)
locate m lm l =
  case M.lookup l lm of
    Just coord -> Just coord
    Nothing -> case M.lookup l m of
      Nothing -> Nothing
      Just (instr : []) -> locateInstruction m lm instr
      Just l' -> do
        let locations = catMaybes $ ((locateInstruction m lm) <$> l')
        (a, _) <- uncons locations
        pure a

--  in ( case initial of
--         Just _ -> initial
--         Nothing ->
--           -- we try to step forward _once_, try to not recurse (??)
--           -- ("MWSQH",[DistanceFrom (-13,83) "RSVDN",LocatedAt (56,89)]  (finding RSVDN)
--           -- but say we know MWSQH through another way, that lets us place RSVDN.
--           -- if this can get more info do something similar for between
--           -- OK this didn't get any hits, double check
--           -- Will try "Between" logic and then see how much further this gets.
--           --
--           -- ghci > instructionsMentioning "MH" (addPlacements m)
--           -- [("MH", [Between "KBPP" "NTGR", Between "NRPCB" "VMWV"])]
--           -- ghci > instructionsMentioning "KBPP" (addPlacements m)
--           -- [("KBPP", [LocatedAt (13032, 13938), Between "DQM" "RSVDN"]), ("MH", [Between "KBPP" "NTGR"])]
--           -- ghci > instructionsMentioning "DQM" (addPlacements m)
--           -- [("DQM", [LocatedAt (13169, 13882)]), ("KBPP", [Between "DQM" "RSVDN"])]
--           -- ghci > instructionsMentioning "RSVDN" (addPlacements m)
--           --
--           -- We should be able to place RSVDN by this.
--           -- KBPP is between LocatedAt (13169, 13882)] and RSVDN
--           -- LocatedAt (13032, 13938) = (LocatedAt (13169, 13882) + RSVDN) / 2
--           -- 1) There is a between statement mentioning it
--           -- 2) The thing mentioning it has an explicit Location
--           -- 3) The thing mapped to (DQM) also has an explicit Location
--           -- this feels so janky, I think we need to maintain explicit
--           -- location maps and unwind equations that way.

--           let x = instructionsMentioning l m
--               betweenFacts =
--                 [ ( fromJust la,
--                     fromJust df,
--                     fromJust la2
--                   )
--                 | (_, instrs) <- x,
--                   let la = locatedAt instrs,
--                   let df = between instrs, -- presumably df includes x
--                   isJust la,
--                   isJust df,
--                   let (l2, _) = fromJust df,
--                   let l2instrs = fromJust $ M.lookup l2 m,
--                   let la2 = locatedAt l2instrs,
--                   isJust la2
--                 ]
--            in if length betweenFacts > 0
--                 then
--                   let (loc1, _, loc2) = betweenFacts !! 0
--                    in Nothing
--                 else Nothing
--                 -- Find every BETWEEN statement mentioning this.
--                 -- See if
--                 -- let x = instructionsMentioning l m
--                 --     distanceFromFacts =
--                 --       [ ( l',
--                 --           case fromJust la of
--                 --             LocatedAt coord -> coord
--                 --             _ -> error "impossible",
--                 --           case fromJust df of
--                 --             DistanceFrom delta _ -> delta
--                 --             _ -> error "impossible"
--                 --         )
--                 --       | (l', instrs) <- x,
--                 --         let la = locatedAt instrs,
--                 --         let df = distanceFrom instrs,
--                 --         isJust la,
--                 --         isJust df
--                 --       ]
--                 --  in if length distanceFromFacts > 0
--                 --       then
--                 --         let (_, coord, deltas) = distanceFromFacts !! 0
--                 --          in trace ("inferrred result for " ++ show l ++ " of " ++ show (add2 coord deltas)) (Just (add2 coord deltas))
--                 --       else Nothing
--     )

part1 :: T.Text -> String
part1 t = let (x, y) = fromJust $ (locate (parseInput t) M.empty "SHOVEL") in show x ++ "," ++ show y

-- | part1
-- >>> part1 "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"
-- "10185,13797"

-- of course X isn't as easy.  well, we can definitely place a subset of these items.  how many?
-- I suppose this is similar to yesterday.  start with a subset of truth, expand it.

identicalLabelsByInstruction :: GpsMap -> M.Map T.Text T.Text
identicalLabelsByInstruction m =
  M.fromList $
    [ (k1, k2)
    | k1 <- M.keys m,
      k2 <- M.keys m,
      k1 < k2,
      length (intersect (fromJust $ M.lookup k1 m) (fromJust $ M.lookup k2 m)) > 0
    ]

-- ghci > (instructionsMentioning "VMWV" m)
-- [("VMWV", [Between "NB" "CTNSRS", Between "NB" "CTNSRS", DistanceFrom (9, 9) "X"]), ("BVNJCT", [Between "VMWV" "B"])]
-- ghci> (instructionsMentioning "NB" m)
-- [("VMWV", [Between "NB" "CTNSRS", Between "NB" "CTNSRS"])]
-- ghci > (instructionsMentioning "CTNSRS" m)
-- [("VMWV", [Between "NB" "CTNSRS", Between "NB" "CTNSRS"])]
-- It seems like there is no way we can place NB and CTNSRS with the information in the puzzle input.
-- ghci> (instructionsMentioning "B" m)
-- [("B", [DistanceFrom (43, 66) "DWWM"]), ("BVNJCT", [Between "BPRRHF" "B", Between "VMWV" "B"])]
-- ghci > (instructionsMentioning "DWWM" m)
-- [("B", [DistanceFrom (43, 66) "DWWM"])]
-- Similarly we can't place DWWM.
-- However, ("BVNJCT", [Between "BPRRHF" "B", Between "VMWV" "B"])]
-- If something is identically between B and two things, then those things must be equal.  We can merge again.
-- ghci> instructionsMentioning "VMWV" m
-- [("VMWV", [DistanceFrom (9, 9) "X", Between "CTNSRS" "NB"]), ("BVNJCT", [Between "B" "VMWV"]), ("MH", [Between "NRPCB" "VMWV"]), ("RRTG", [Between "GN" "VMWV"])]
-- So to place VMWV, we can either place one of these three pairs - B/BVNJCT, MH/NRPCB, RRTG/GN.

betweensOverlapMapping :: GpsInstruction -> GpsInstruction -> Maybe (T.Text, T.Text)
betweensOverlapMapping (Between l1 l2) (Between l1' l2') =
  if
    | l1 == l1' -> Just (l2, l2')
    | l1 == l2' -> Just (l2, l1')
    | l2 == l1' -> Just (l1, l2')
    | l2 == l2' -> Just (l1, l1')
    | otherwise -> Nothing
betweensOverlapMapping _ _ = Nothing

identicalLabelsByBetween :: GpsMap -> M.Map T.Text T.Text
identicalLabelsByBetween m =
  M.fromList $
    [ fromJust m'
    | (_, instrlist) <- M.toList m,
      i1 <- instrlist,
      i2 <- instrlist,
      let m' = betweensOverlapMapping i1 i2,
      isJust m',
      let (l1, l2) = fromJust m',
      l1 < l2
    ]

distanceFromOverlapMapping :: GpsInstruction -> GpsInstruction -> Maybe (T.Text, T.Text)
distanceFromOverlapMapping (DistanceFrom coord l1) (DistanceFrom coord' l2) =
  if
    | coord == coord' -> Just (l1, l2)
    | otherwise -> Nothing
distanceFromOverlapMapping _ _ = Nothing

identicalLabelsByDistanceFrom :: GpsMap -> M.Map T.Text T.Text
identicalLabelsByDistanceFrom m =
  M.fromList $
    [ fromJust m'
    | (_, instrlist) <- M.toList m,
      i1 <- instrlist,
      i2 <- instrlist,
      let m' = distanceFromOverlapMapping i1 i2,
      isJust m',
      let (l1, l2) = fromJust m',
      l1 < l2
    ]

mergeLabels :: GpsMap -> M.Map T.Text T.Text -> GpsMap
mergeLabels m labels =
  M.fromListWith (++) $
    [(l', distinct $ ((renameInstruction labels) <$> instr)) | (l, instr) <- M.toList m, let l' = M.findWithDefault l l labels]

parseInputWithMerging :: T.Text -> GpsMap
parseInputWithMerging t = do
  let helper m' =
        let l1 = (identicalLabelsByInstruction m')
         in if length l1 == 0
              then
                let l2 = (identicalLabelsByBetween m')
                 in if length l2 == 0
                      then
                        let l3 = (identicalLabelsByDistanceFrom m')
                         in if length l3 == 0
                              then m'
                              else
                                helper (mergeLabels m' l3)
                      else
                        helper (mergeLabels m' l2)
              else
                helper (mergeLabels m' l1)
   in helper (parseInput t)

type LocationMap = M.Map T.Text (Int, Int)

placements :: GpsMap -> LocationMap -> LocationMap
placements m lm =
  M.fromList $
    mapMaybe
      (\(l, o) -> if isJust o then Just (l, fromJust o) else Nothing)
      [(l, locate m lm l) | l <- M.keys m]

-- this gets me to 335 / 548 placed, so I am missing another inference rule
-- Between might be able to be chained, can I find some examples in the input?
-- there are some second order things, e.g. A is between B/C and D/E -> B + C = D + E, implies 3 knowns -> 1 unknown
-- Will take a look tomorrow
findNewPlacements :: GpsMap -> LocationMap -> LocationMap
findNewPlacements m lm =
  M.fromList $
    ( [ (l2, (lx, ly))
      | (l, instrl) <- M.toList m,
        instr <- instrl,
        case instr of
          Between l1 _ -> (M.member l lm) && (M.member l1 lm)
          _ -> False,
        let (l1, l2) = betweenToPair instr,
        not (M.member l2 lm),
        -- Known is Between Unknown and Known --> can find unknown
        let (x, y) = fromJust $ M.lookup l lm,
        let (x', y') = fromJust $ M.lookup l1 lm,
        -- l = (l1Loc + x) / 2
        let (lx, ly) = (2 * x - x', 2 * y - y')
      ]
        ++ [ (l1, (lx, ly))
           | (l, instrl) <- M.toList m,
             instr <- instrl,
             case instr of
               Between _ l2 -> (M.member l lm) && (M.member l2 lm)
               _ -> False,
             let (l1, l2) = betweenToPair instr,
             not (M.member l1 lm),
             -- reverse of previous rule, same logic
             let (x, y) = fromJust $ M.lookup l lm,
             let (x', y') = fromJust $ M.lookup l2 lm,
             -- l = (l1Loc + x) / 2
             let (lx, ly) = (2 * x - x', 2 * y - y')
           ]
        ++ [ (l, (lx, ly))
           | (l', instrl) <- M.toList m,
             instr <- instrl,
             M.member l' lm,
             case instr of
               DistanceFrom _ _ -> True
               _ -> False,
             let ((dx, dy), l) = distanceFromToPair instr,
             not (M.member l lm),
             -- Known is DistanceFrom Unknown
             let (x, y) = fromJust $ M.lookup l' lm,
             -- ez.  I guess
             let (lx, ly) = (x - dx, y - dy)
           ]
    )

calculatePlacements :: GpsMap -> LocationMap -> LocationMap
calculatePlacements m lm =
  let newPlacements = findNewPlacements m lm
   in if length newPlacements == 0
        then
          lm
        else
          let nextLm = (M.union newPlacements lm)
           in calculatePlacements m (M.union nextLm (placements m nextLm))

labelsBeneath :: T.Text -> GpsMap -> S.Set T.Text -> S.Set T.Text
labelsBeneath l m visited =
  if S.member l visited
    then
      visited
    else
      foldl'
        ( \visited1 (s, instrlist) ->
            let visited2 = labelsBeneath s m visited1
             in foldl'
                  ( \visited3 instr ->
                      foldl'
                        ( \visited4 l' ->
                            labelsBeneath l' m visited4
                        )
                        visited3
                        (labels instr)
                  )
                  visited2
                  instrlist
        )
        (S.insert l visited)
        (instructionsMentioning l m)

-- these are the ones beneath X that we can place
-- ghci > S.intersection (S.fromList $ M.keys finalPlacements) (labelsBeneath "X" m (S.empty))
-- fromList ["BGJ", "BH", "BKP", "BM", "BSBB", "BVFQR", "CFFP", "CH", "CMF", "CQRMT", "CV", "CWDHBG", "D", "DBHF", "DCJR", "DD", "DP", "DQM", "DTHKT", "DW", "FD", "FGMHM", "FKFQ", "FQBMJ", "FVQHP", "GJSRG", "GMHKCC", "GNTSDT", "GVQMV", "HCWQ", "HDKDM", "HGNJV", "HMF", "HS", "JCV", "JDBMHQ", "JDVVCJ", "JDWDPQ", "JJ", "JKHF", "JNFWF", "JPJQT", "JQGWWC", "JRCDR", "KBPP", "KCTMNM", "KCWNF", "KHSK", "KHTTB", "KJ", "KMNBG", "KN", "KPKT", "KRWJMD", "MCBPF", "MCWH", "MDRNT", "MDTKMF", "MF", "MHQGT", "MKTQ", "MNVH", "MPTRKK", "MQFMSN", "MTKKKN", "MTVDD", "MWSQH", "NGPPDV", "NNMHN", "NNT", "NSHPGV", "NT", "NV", "NW", "PBHCG", "PBTDK", "PCC", "PFMKG", "PHP", "PJKWN", "PJTW", "PK", "PKGKK", "PNPSDB", "PNVFVM", "PQWD", "PQWWG", "PR", "PTMWNW", "PWK", "QBC", "QBJB", "QBMHTQ", "QF", "QGMCN", "QM", "QMF", "QMQT", "QNJ", "QNVG", "QPD", "QS", "QSBHJ", "QTDFT", "QVVMN", "QWWNRF", "RBBDGK", "RBBNHQ", "RJWBDB", "RNC", "RNCH", "RNV", "RNVGT", "RSRG", "RSVDN", "RWHKWM", "RWNBK", "RWP", "RWPPFH", "RWVHH", "SDWFK", "SGR", "SHVJ", "SJQ", "SMW", "SNFSQV", "SNGBCF", "SNWSF", "SPWPH", "SSVQK", "TC", "TCD", "TGP", "TJVPNW", "TPCRNS", "TSDTNQ", "TSHDNQ", "TSHN", "TSJMHV", "TV", "TVBNQ", "TWKDNK", "VBKKM", "VBMQG", "VBSJJT", "VCCBB", "VCKWFR", "VCWGP", "VGR", "VMJ", "VMVT", "VN", "VNKN", "VQFWB", "VRNGF", "VRWNSN", "VSGR", "VVH", "VW", "VWS", "VWTK", "WB", "WBPJN", "WCNT", "WDH", "WDWF", "WFBJK", "WFFMWK", "WFSGT", "WHWM", "WKQHW", "WMP", "WNB", "WQF", "WQT", "WRD", "WRV", "WS", "WVC", "WVH", "WVNB", "WW"]

-- these are the ones we can't (yet)
-- ghci > S.difference (labelsBeneath "X" m (S.empty)) (S.fromList $ M.keys finalPlacements)
-- fromList ["B", "BBK", "BCCNF", "BCH", "BF", "BFCQ", "BFP", "BGBVGF", "BHCHWT", "BHMCJ", "BHS", "BJ", "BJDG", "BKDD", "BKHP", "BKWGHB", "BMP", "BMTSVV", "BNDGW", "BNNCFS", "BP", "BQF", "BQJQJQ", "BQQN", "BSRMWW", "BTFRPV", "BVBNN", "BVMR", "BVNJCT", "BWJK", "BWJSCN", "BWVDJN", "C", "CBKM", "CBKVMD", "CCP", "CGJPMR", "CHBWTC", "CJVMHF", "CJW", "CKBQ", "CMJ", "CNBP", "CP", "CSFVVF", "CSW", "CTFF", "CTNSRS", "CVRD", "CVTNMH", "CVWVG", "CWFBW", "CWSMJ", "DBHJ", "DBSJ", "DCF", "DFN", "DGBH", "DHHVFG", "DHT", "DJBHC", "DKSKJ", "DKWG", "DKWWS", "DN", "DNFJRN", "DNTNJ", "DPJPPV", "DPP", "DPPJJ", "DRCBN", "DSQ", "DSQMQ", "DTC", "DTG", "DV", "DVDS", "DWFCWH", "DWWM", "FBFBBF", "FBMKNP", "FC", "FCFQD", "FFB", "FFNN", "FGKR", "FGS", "FGTJW", "FHVDR", "FJD", "FJM", "FJNDJM", "FK", "FKBR", "FKKJ", "FKNB", "FN", "FNK", "FQVS", "FQW", "FRKDJ", "FS", "FSGWDR", "FSSGVV", "FTKPRM", "FVF", "FWCH", "FWFJ", "FWP", "G", "GB", "GBPB", "GC", "GCQGTT", "GCRHQW", "GCSPJC", "GGDHS", "GHB", "GHHWC", "GHM", "GJBHTW", "GKGJQG", "GKKDG", "GKVD", "GM", "GMGBK", "GN", "GNRW", "GPBWF", "GPPQ", "GPTBSK", "GPV", "GQPRKQ", "GR", "GRPKCF", "GS", "GSBP", "GSTW", "GSVWF", "GTKS", "GTTF", "GWKWP", "GWMWFT", "HCHJG", "HCSG", "HD", "HDVFMD", "HDWW", "HFDR", "HFM", "HFN", "HH", "HJSF", "HNNBK", "HNVWGS", "HPDNT", "HQWGMM", "HRMR", "HTF", "HTWGW", "HVC", "JCT", "JD", "JDD", "JDN", "JDVM", "JFCKT", "JFVSS", "JG", "JGFSH", "JH", "JHFWMK", "JKB", "JKFV", "JMWV", "JP", "JPTG", "JQD", "JQS", "JQSJ", "JQVF", "JSK", "JSVRS", "JTV", "JVH", "JVQSP", "JVR", "KB", "KBGPMS", "KBWGC", "KCFB", "KCFP", "KCH", "KCRN", "KDGCRW", "KGW", "KGWHD", "KJBPJ", "KJM", "KJN", "KK", "KQ", "KQPDJG", "KR", "KRQ", "KTHPRW", "KTQGVJ", "KVT", "KWBDH", "KWD", "KWK", "KWKR", "KWVG", "MBK", "MCG", "MDPB", "MDSTK", "MFJ", "MFMK", "MGBN", "MGS", "MH", "MJHR", "MK", "MKBNW", "MKJP", "MKVHQ", "MM", "MMMDGR", "MMPN", "MMPQTF", "MN", "MNBC", "MP", "MPSTJ", "MRTJQ", "MSFGH", "MT", "MTJC", "MW", "NB", "NCPM", "NDN", "NFKJ", "NFMG", "NGCNJ", "NGDHR", "NGQTHT", "NGT", "NHH", "NJ", "NKRW", "NKVMWF", "NM", "NMVCFK", "NNCVCD", "NQ", "NQWCJ", "NRPCB", "NSFH", "NSHJJH", "NSMVC", "NSVJST", "NTGR", "P", "PBCGS", "PBS", "PBTJMC", "PBWNQB", "PC", "PCCBN", "PCWB", "PDMHC", "PFPS", "PG", "PGHVHJ", "PHCVVJ", "PHKBH", "PJGBK", "PKNKVS", "PPFCC", "PPKB", "PQRHMQ", "PRVHVC", "PRVQR", "PV", "PVDC", "PVJWPG", "PWD", "QBF", "QBJDFR", "QBNBKJ", "QBQS", "QC", "QCB", "QCSCJ", "QFDJV", "QFHQT", "QGS", "QH", "QHRT", "QHWV", "QJBGT", "QKVGTK", "QMCK", "QMM", "QN", "QNJM", "QPBJCJ", "QPF", "QRB", "QRDWS", "QRGRP", "QT", "QTBFH", "QTFM", "QTMQ", "QTQSGR", "QVF", "QVKC", "QVWW", "QWG", "QWSFB", "RBH", "RCH", "RCN", "RDRNRF", "RH", "RHCSBF", "RHPD", "RJ", "RJBPCB", "RJTFM", "RK", "RKVH", "RMBGC", "RMD", "RMJFDW", "RN", "RNH", "RNTWF", "RP", "RPRVCR", "RPRVHD", "RPW", "RQHJ", "RQNPNV", "RRH", "RRNVH", "RRTG", "RSFSN", "RTNKBS", "RVC", "S", "SGQCS", "SGQHV", "SHS", "SJDQ", "SJTPQ", "SKRFR", "SMGJJ", "SMWKB", "SN", "SNJ", "SPNSR", "SPPGNT", "SQCKSK", "SQJVQ", "SQMN", "SQPGS", "SRM", "STQ", "SVMHHC", "SVW", "TBGVM", "TBM", "TBSB", "TF", "TFFCPP", "TFRG", "TG", "TGF", "THDD", "TJQJF", "TJVDBV", "TNH", "TNJR", "TNQ", "TPN", "TQ", "TQM", "TRM", "TSFHJ", "TSHP", "TT", "TTTFBP", "TVPKB", "TWFBT", "TWG", "TWV", "V", "VB", "VBDFG", "VBJDPQ", "VBPK", "VD", "VDBW", "VDTBV", "VFDTHK", "VFTK", "VGGV", "VGH", "VGJRCK", "VHRKHD", "VJFFS", "VJNQD", "VJSCM", "VMFH", "VMKVP", "VMVM", "VMWV", "VNQWNW", "VNTM", "VPB", "VPRC", "VRDRN", "VRR", "VS", "VSGF", "VSKGQ", "VTNDC", "VTPCNG", "VTVTH", "VWD", "VWFMQ", "WBC", "WCJGNS", "WCSR", "WD", "WDCDN", "WDQPC", "WFFC", "WFGP", "WGD", "WGRM", "WGRTF", "WHC", "WHWR", "WJBPD", "WJND", "WJPN", "WMB", "WNHKH", "WPBG", "WPQBW", "WQ", "WSCHPV", "WTGBV", "WTSHQR", "WV", "WVF", "WVHBV", "WVJGCH", "WWCQ", "WWK", "X"]
-- some of these can never be placed but I'm not certain how fruitful pruning will be

-- OK, we can try lp_solve

xvar :: T.Text -> String
xvar l = T.unpack l ++ "_x"

yvar :: T.Text -> String
yvar l = T.unpack l ++ "_y"

instrToLpSolve :: T.Text -> GpsInstruction -> [Char]
instrToLpSolve l1 (DistanceFrom (dx, dy) l2) =
  xvar l1
    ++ " = "
    ++ xvar l2
    ++ " "
    ++ (if dx < 0 then ("- " ++ show (-dx)) else "+ " ++ (show dx))
    ++ ";\n"
    ++ yvar l1
    ++ " = "
    ++ yvar l2
    ++ " "
    ++ (if dy < 0 then ("- " ++ show (-dy)) else "+ " ++ (show dy))
    ++ ";"
instrToLpSolve l1 (LocatedAt (x, y)) =
  xvar l1
    ++ " = "
    ++ (show x)
    ++ ";\n"
    ++ yvar l1
    ++ " = "
    ++ (show y)
    ++ ";"
instrToLpSolve l1 (Between l2 l3) =
  "2 * "
    ++ xvar l1
    ++ " = "
    ++ xvar l2
    ++ " + "
    ++ xvar l3
    ++ ";"
    ++ "\n"
    ++ "2 * "
    ++ yvar l1
    ++ " = "
    ++ yvar l2
    ++ " + "
    ++ yvar l3
    ++ ";"

toLpSolve :: GpsMap -> String
toLpSolve m =
  "min: X_x X_y;\n" ++ constraints ++ "\n" ++ moreConstraints ++ labelStatement
  where
    allLabels = distinct $ concatMap (\(l, instrlist) -> [l] ++ concatMap labels instrlist) (M.toList m)
    labelStatement = "int " ++ (intercalate "," [T.unpack l ++ "_x," ++ T.unpack l ++ "_y" | l <- allLabels]) ++ ";"
    constraints = intercalate "\n" [instrToLpSolve l instr | (l, instrl) <- M.toList m, instr <- instrl]
    moreConstraints =
      concat
        ( [ "0 <= "
              ++ xvar l
              ++ " <= 100000;\n"
              ++ "0 <= "
              ++ yvar l
              ++ " <= 100000;\n"
          | l <- allLabels
          ]
        )

part2 :: T.Text -> String
-- part2 t = let (x, y) = fromJust $ (locate (parseInput t) "X") in show x ++ "," ++ show y
part2 _ = "banana"
