{-# LANGUAGE  BlockArguments #-}
{-# LANGUAGE  TupleSections #-}
{-# LANGUAGE  MultiWayIf #-}
{-# LANGUAGE  OverloadedStrings #-}
{-# LANGUAGE  FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE TypeApplications #-}

module Py (reggression) where

import Algorithm.SRTree.Likelihoods
import Control.Monad.State.Strict

import Algorithm.EqSat.Egraph
import Algorithm.EqSat.Build
import Algorithm.EqSat.Info
import Algorithm.EqSat.Queries
import Algorithm.EqSat.DB
import Algorithm.EqSat.Simplify

import qualified Data.IntMap as IM
import Data.Maybe (fromJust)
import Data.SRTree
import Data.SRTree.Recursion
import Data.SRTree.Datasets
import Data.SRTree.Eval
import Data.SRTree.Print hiding ( printExpr )
import System.Random
import qualified Data.Map as Map
import Data.Map ( Map )
import qualified Data.IntMap.Strict as IntMap
import Data.Char ( toLower, toUpper )

import Util
import Commands
import Data.List ( isInfixOf )
import Text.Read hiding (get)
import Control.Monad ( when )
import Data.Binary ( encode )
import qualified Data.ByteString.Lazy as BS
import qualified Data.ByteString.Char8 as B

import Algorithm.EqSat.SearchSR hiding (io, myCost)
import Text.Read (readMaybe)

-- | Extract bracket-enclosed filter strings from a list of words.
-- \"words\" splits \"[size = 5]\" into [\"[size\", \"=\", \"5]\"].
-- This rejoins and extracts the [...] tokens as raw filter strings.
parseFiltersFromArgs :: [String] -> [String]
parseFiltersFromArgs [] = []
parseFiltersFromArgs ws =
  let rejoined = unwords ws
      go ('[' : rest) = case break (== ']') rest of
                          (content, ']':rest') -> (filter (/= ' ') content) : go rest'
                          _                   -> []
      go (_ : rest) = go rest
      go []         = []
  in go rejoined

-- | Drop bracket-enclosed filter groups (\"[size=5]\") from a raw argument
-- string, leaving the remaining tokens (e.g. \"with ci data FILE\") intact.
dropFilterGroups :: String -> String
dropFilterGroups s =
  case break (== '[') s of
    (pre, '[' : rest) -> pre <> " " <> dropFilterGroups (drop 1 (dropWhile (/= ']') rest))
    (pre, _)          -> pre

-- | Parse the trailing \"[with] ci [data FILE]\" flag from a command's raw
-- argument words. Returns @(ci, dataPath)@. Both the \"top ... with ci\" and
-- the \"top-pattern ... ci\" spellings are accepted.
parseCIFlag :: [String] -> (Bool, Maybe String)
parseCIFlag ws =
  case words (dropFilterGroups (unwords ws)) of
    "with" : "ci" : rest -> (True, dataPathOf rest)
    "ci" : rest          -> (True, dataPathOf rest)
    _                    -> (False, Nothing)
  where
    dataPathOf ("data" : p : _) = Just p
    dataPathOf _                = Nothing

printFun :: [String] -> [DataSet] -> [DataSet] -> Loss -> PrintResults -> MyEGraph String
printFun varnames _          _         _    (MultiExprs eids) = printSimpleMultiExprs varnames eids
printFun varnames datatrains datatests loss (SingleExpr eid)  = printExpr varnames datatrains datatests loss eid
printFun varnames _          _         _    (Counts pats)     = printMultiCounts pats
printFun varnames _          _         _    (SimpleStr str)   = pure str
printFun varnames _          _         _    NoPrint           = pure ""
printFun varnames _          _         _    (MultiTrees ts)   = printSimpleMultiTrees varnames ts
printFun varnames _          _         _    (MultiClass eids) = printEClasses eids
runIfRight varnames cmd = case cmd of
                            Left err -> pure $ "wrong command format."
                            Right c  -> run c >>= printFun varnames [] [] (NLL Gaussian)



-- | Split a possibly colon-separated "egraph_path:fit_path" pair.
-- If there is no colon, both paths are set to the same value (backward compat).
splitColon :: String -> (String, String)
splitColon s = case break (== ':') s of
  (path, ':':fitPath) -> (path, fitPath)
  _                   -> (s, s)

-- | Check if a command string is DB-native (opens its own SQLite connections
-- and does not need the in-memory EGraph state or binary round-trip).
-- All commands are now DB-native.
isDBCommand :: String -> Bool
isDBCommand _ = True

persistCmd varnames (fname:ds:_) = let (f, fp) = splitColon fname in run (Persist f fp ds) >>= printFun varnames [] [] (NLL Gaussian)
persistCmd varnames _ = helpCmd ["persist"]

loadCmd varnames (fname:ds:_) = let (f, fp) = splitColon fname in run (LoadDB f fp ds) >>= printFun varnames [] [] (NLL Gaussian)
loadCmd varnames _ = helpCmd ["load"]

importCmd varnames loss vars (db:eqs:ds:_) = let (f, fp) = splitColon db in run (ImportDB f fp eqs ds loss vars True) >>= printFun varnames [] [] loss
importCmd varnames _ _ _ = helpCmd ["import"]

eqSatCmd varnames (fname:ds:n:rest) = case readMaybe @Int n of
                                        Nothing -> pure "The n must be an integer."
                                        Just k  -> let (f, fp) = splitColon fname
                                                       rs = if null rest then "default" else unwords rest
                                                   in run (DBEqSat f fp ds k rs) >>= printFun varnames [] [] (NLL Gaussian)
eqSatCmd varnames _ = helpCmd ["eqsat"]

eqSatFrontierCmd varnames (fname:ds:n:rest) = case readMaybe @Int n of
                                        Nothing -> pure "The n must be an integer."
                                        Just k  -> let (f, fp) = splitColon fname
                                                       rs = if null rest then "default" else unwords rest
                                                   in run (DBEqSatFrontier f fp ds k rs) >>= printFun varnames [] [] (NLL Gaussian)
eqSatFrontierCmd varnames _ = helpCmd ["eqsat-frontier"]

insertCmd varnames (fname:ds:alg:args) = let (f, fp) = splitColon fname in run (DBInsert f fp ds alg (unwords args)) >>= printFun varnames [] [] (NLL Gaussian)
insertCmd varnames _ = helpCmd ["insert"]

-- | Insert and report whether the expression already existed: \"EID,1\"
-- (existing) or \"EID,0\" (new). No fitting/evaluation is performed.
insertCheckCmd varnames (fname:ds:alg:args) = let (f, fp) = splitColon fname in run (DBInsertCheck f fp ds alg (unwords args)) >>= printFun varnames [] [] (NLL Gaussian)
insertCheckCmd varnames _ = helpCmd ["insert-check"]

setFitCmd varnames (fname:ds:eid:fit:_) = case (readMaybe @Int eid, readMaybe @Double fit) of
    (Just e, Just f) -> let (fp, fp') = splitColon fname in run (DBSetFit fp fp' ds e f) >>= printFun varnames [] [] (NLL Gaussian)
    _                -> pure "set-fit requires EID FITNESS as numbers"
setFitCmd varnames _ = helpCmd ["set-fit"]

topCmd varnames loss (fname:ds:n:rest) = case readMaybe @Int n of
                                    Nothing -> pure "The n must be an integer."
                                    Just k  -> let (f, fp) = splitColon fname
                                                   rawFilters = parseFiltersFromArgs rest
                                                   (ci, mData) = parseCIFlag rest
                                               in run (DBTop f fp ds k varnames rawFilters ci mData loss) >>= printFun varnames [] [] (NLL Gaussian)
topCmd varnames _ _ = helpCmd ["top"]

distCmd varnames (fname:ds:n:_) = case readMaybe @Int n of
                                    Nothing -> pure "The n must be an integer."
                                    Just k  -> let (f, fp) = splitColon fname in run (DBDist f fp ds k) >>= printFun varnames [] [] (NLL Gaussian)
distCmd varnames _ = helpCmd ["distribution"]

countCmd varnames (fname:op:_) = let (f, fp) = splitColon fname in run (DBCount f fp op) >>= printFun varnames [] [] (NLL Gaussian)
countCmd varnames _ = helpCmd ["count"]

paretoCmd varnames loss (fname:ds:rest) = let (f, fp) = splitColon fname
                                              (ci, mData) = parseCIFlag rest
                                              byFitness = not ("by dl" `isInfixOf` map toLower (unwords rest))
                                          in run (DBPareto f fp ds ci byFitness mData loss) >>= printFun varnames [] [] (NLL Gaussian)
paretoCmd varnames _ _ = helpCmd ["pareto"]

streamCmd varnames (fname:op:n:_) = case readMaybe @Int n of
                                        Nothing -> pure "The n must be an integer."
                                        Just k  -> let (f, fp) = splitColon fname in run (DBStream f fp op k) >>= printFun varnames [] [] (NLL Gaussian)
streamCmd varnames _ = helpCmd ["stream"]

pushFitCmd varnames (fname:ds:_) = let (f, fp) = splitColon fname in run (PushFit f fp ds) >>= printFun varnames [] [] (NLL Gaussian)
pushFitCmd varnames _ = helpCmd ["push-fit"]

refreshFitCmd varnames (fname:ds:_) = let (f, fp) = splitColon fname in run (RefreshFit f fp ds) >>= printFun varnames [] [] (NLL Gaussian)
refreshFitCmd varnames _ = helpCmd ["refresh-fitness"]

reportCmd varnames (fname:ds:path:testData:eid:rest) = case readMaybe @Int eid of
    Nothing -> pure "The id must be an integer."
    Just n  -> let (f, fp) = splitColon fname
                   (ci, _) = parseCIFlag rest
                   restWords = filter (`notElem` ["with", "ci"]) rest
                   lossName = if null restWords then "Gaussian" else unwords restWords
               in run (DBReport f fp ds path testData n ci lossName) >>= printFun varnames [] [] (NLL Gaussian)
reportCmd varnames _ = helpCmd ["report"]

optimizeCmd varnames (fname:ds:path:eid:rest) = case readMaybe @Int eid of
    Nothing -> pure "The id must be an integer."
    Just n  -> let (f, fp) = splitColon fname
                   (ci, _) = parseCIFlag rest
                   restWords = filter (`notElem` ["with", "ci"]) rest
                   lossName = if null restWords then "Gaussian" else unwords restWords
               in run (DBOptimize f fp ds path n ci lossName) >>= printFun varnames [] [] (NLL Gaussian)
optimizeCmd varnames _ = helpCmd ["optimize"]

subtreesCmd varnames (fname:ds:eid:_) = case readMaybe @Int eid of
    Nothing -> pure "The id must be an integer."
    Just n  -> let (f, fp) = splitColon fname in run (DBSubtrees f fp ds n) >>= printFun varnames [] [] (NLL Gaussian)
subtreesCmd varnames _ = helpCmd ["subtrees"]

getNExprsCmd varnames (fname:ds:n:eid:rest) = case (readMaybe @Int n, readMaybe @Int eid) of
    (Just k, Just e) -> let (f, fp) = splitColon fname
                            opts = unwords rest
                       in run (DBGetNExprs f fp ds k e opts) >>= printFun varnames [] [] (NLL Gaussian)
    _ -> pure "getNExprs requires N EID as integers"
getNExprsCmd varnames _ = helpCmd ["getNExprs"]

getNEclassesCmd varnames (fname:ds:n:eid:_) = case (readMaybe @Int n, readMaybe @Int eid) of
    (Just k, Just e) -> let (f, fp) = splitColon fname in run (DBGetNEclasses f fp ds k e) >>= printFun varnames [] [] (NLL Gaussian)
    _ -> pure "getNEclasses requires N EID as integers"
getNEclassesCmd varnames _ = helpCmd ["getNEclasses"]

canonicalEidCmd varnames (fname:ds:eid:_) = case readMaybe @Int eid of
    Nothing -> pure "The id must be an integer."
    Just n  -> let (f, fp) = splitColon fname in run (DBCanonicalEid f fp ds n) >>= printFun varnames [] [] (NLL Gaussian)
canonicalEidCmd varnames _ = helpCmd ["canonical-eid"]

canonicalExprsCmd varnames (fname:ds:rest) =
    let (f, fp) = splitColon fname
        parseN []    = Just 0
        parseN (x:_) = readMaybe @Int x
    in case parseN rest of
         Nothing -> pure "The n must be an integer."
         Just k  -> run (DBCanonicalExprs f fp ds k) >>= printFun varnames [] [] (NLL Gaussian)
canonicalExprsCmd varnames _ = helpCmd ["canonical-expressions"]

fittedExprsCmd varnames (fname:ds:rest) =
    let (f, fp) = splitColon fname
        parseN []    = Just 0
        parseN (x:_) = readMaybe @Int x
    in case parseN rest of
         Nothing -> pure "The n must be an integer."
         Just k  -> run (DBFittedExprs f fp ds k) >>= printFun varnames [] [] (NLL Gaussian)
fittedExprsCmd varnames _ = helpCmd ["fitted-expressions"]

eclassTerminalsCmd varnames (fname:ds:eid:_) = case readMaybe @Int eid of
    Nothing -> pure "The id must be an integer."
    Just n  -> let (f, fp) = splitColon fname in run (DBEClassTerminals f fp ds n) >>= printFun varnames [] [] (NLL Gaussian)
eclassTerminalsCmd varnames _ = helpCmd ["eclass-terminals"]

enodeInfoCmd varnames (fname:ds:eid:_) = case readMaybe @Int eid of
    Nothing -> pure "The id must be an integer."
    Just n  -> let (f, fp) = splitColon fname in run (DBENodeInfo f fp ds n) >>= printFun varnames [] [] (NLL Gaussian)
enodeInfoCmd varnames _ = helpCmd ["getENodeInfo"]

topPatternCmd varnames loss (fname:ds:n:rest) = case readMaybe @Int n of
    Nothing -> pure "The n must be an integer."
    Just k  -> let (f, fp) = splitColon fname
                   -- Separate pattern from flags: "root", "not" and "ci" are
                   -- flags; "data FILE" carries the CI dataset path
                   isRoot = "root" `elem` rest
                   negate = "not" `elem` rest
                   (ci, mData) = parseCIFlag rest
                   flagToks = ["root", "not", "ci", "with", "data"] <> maybe [] pure mData
                   pat = unwords (filter (`notElem` flagToks) rest)
               in run (DBTopPattern f fp ds k pat isRoot negate (if ci then mData else Nothing) loss) >>= printFun varnames [] [] (NLL Gaussian)
topPatternCmd varnames _ _ = helpCmd ["top-pattern"]

distributionPatternCmd varnames (fname:ds:n:_) = case readMaybe @Int n of
    Nothing -> pure "The n must be an integer."
    Just k  -> let (f, fp) = splitColon fname in run (DBDistribution f fp ds k) >>= printFun varnames [] [] (NLL Gaussian)
distributionPatternCmd varnames _ = helpCmd ["distribution-pattern"]

modularityCmd varnames (fname:ds:n:_) = case readMaybe @Int n of
    Nothing -> pure "The n must be an integer."
    Just k  -> let (f, fp) = splitColon fname in run (DBModularity f fp ds k) >>= printFun varnames [] [] (NLL Gaussian)
modularityCmd varnames _ = helpCmd ["modularity"]

countPatCmd varnames (fname:ds:pat:n:_) = case readMaybe @Int n of
    Nothing -> pure "The n must be an integer."
    Just k  -> let (f, fp) = splitColon fname in run (DBCountPat f fp ds pat k) >>= printFun varnames [] [] (NLL Gaussian)
countPatCmd varnames _ = helpCmd ["count-pattern"]

patternMapCmd varnames (fname:ds:rest) = case readMaybe @Int (last rest) of
    Nothing -> helpCmd ["pattern-map"]
    Just k  -> let (f, fp) = splitColon fname
                   n = show k
                   pat = unwords (init rest)
               in run (DBPatternMap f fp ds pat k) >>= printFun varnames [] [] (NLL Gaussian)
patternMapCmd varnames _ = helpCmd ["pattern-map"]

extractPatCmd varnames (fname:ds:eid:_) = case readMaybe @Int eid of
    Nothing -> pure "The id must be an integer."
    Just n  -> let (f, fp) = splitColon fname in run (DBExtractPat f fp ds n) >>= printFun varnames [] [] (NLL Gaussian)
extractPatCmd varnames _ = helpCmd ["extract-pattern"]

patternInstancesCmd varnames (fname:ds:n:minSize:maxSize:rootsFile:_) =
    case (readMaybe @Int n, readMaybe @Int minSize, readMaybe @Int maxSize) of
      (Just k, Just ms, Just xs) ->
        let (f, fp) = splitColon fname
        in run (DBPatternInstances f fp ds k ms xs rootsFile)
             >>= printFun varnames [] [] (NLL Gaussian)
      _ -> helpCmd ["pattern-instances"]
patternInstancesCmd varnames _ = helpCmd ["pattern-instances"]

distTokensCmd varnames (fname:ds:n:_) = case readMaybe @Int n of
                                        Nothing -> pure "The n must be an integer."
                                        Just k  -> let (f, fp) = splitColon fname in run (DBDistTokens f fp ds k) >>= printFun varnames [] [] (NLL Gaussian)
distTokensCmd varnames _ = helpCmd ["distribution-tokens"]

profileDataCmd varnames loss (fname:ds:eid:dataPath:_) = case readMaybe @Int eid of
    Nothing -> pure "The id must be an integer."
    Just n  -> let (f, fp) = splitColon fname in run (DBProfileData f fp ds n dataPath loss) >>= printFun varnames [] [] (NLL Gaussian)
profileDataCmd varnames _ _ = helpCmd ["profile-data"]

predictionDataCmd varnames loss (fname:ds:eid:dataPath:_) = case readMaybe @Int eid of
    Nothing -> pure "The id must be an integer."
    Just n  -> let (f, fp) = splitColon fname in run (DBPredictionData f fp ds n dataPath loss) >>= printFun varnames [] [] (NLL Gaussian)
predictionDataCmd varnames _ _ = helpCmd ["prediction-data"]

commands = ["help", "top", "distribution", "distribution-pattern", "count", "modularity", "pareto", "report", "optimize", "eqsat", "eqsat-frontier", "insert", "insert-check", "set-fit", "stream", "push-fit", "refresh-fitness", "subtrees", "getNExprs", "getNEclasses", "canonical-eid", "canonical-expressions", "fitted-expressions", "eclass-terminals", "getENodeInfo", "top-pattern", "count-pattern", "pattern-map", "extract-pattern", "pattern-instances", "distribution-tokens", "profile-data", "prediction-data", "load", "import", "persist"]

topHlp = "top FILE DATASET N [with ci [data FILE]]: top-N e-classes by fitness from the SQLite database FILE. With ci, appends profile-likelihood CIs for the parameters (requires the data FILE)."

distHlp = "distribution FILE DATASET N: number of evaluated e-classes per model size (size <= N) from the SQLite database FILE."

modHlp = "modularity FILE DATASET N: find reusable sub-components in top-N expressions from the SQLite database FILE."

countHlp = "count FILE OP: number of e-classes containing an e-node with operator OP (e.g. EAdd, EMul, LogAbs) from the SQLite database FILE."

hlpMap = Map.fromList $ Prelude.zip commands
                            [ "help <cmd>: shows a brief explanation for the command."
                            , "top FILE DATASET N [with ci [data FILE]]: top-N e-classes by fitness from the SQLite database FILE. With ci, appends profile-likelihood CIs for the parameters (requires the data FILE)."
                            , "distribution FILE DATASET N: number of evaluated e-classes per model size (size <= N) from the SQLite database FILE."
                            , "distribution-pattern FILE DATASET N: pattern enumeration over top-N expressions from the SQLite database FILE."
                            , "count FILE OP: number of e-classes containing an e-node with operator OP (e.g. EAdd, EMul, LogAbs) from the SQLite database FILE."
                            , "modularity FILE DATASET N: find reusable sub-components in top-N expressions from the SQLite database FILE."
                            , "pareto FILE DATASET [with ci [data FILE]] [by fitness|by dl]: Pareto front over (fitness, size) from the SQLite database FILE."
                            , "report FILE DATASET N: display a detailed report for e-class N from the SQLite database FILE."
                            , "optimize FILE DATASET N: (re)optimize e-class N using NLopt, write fitness back to the SQLite database FILE."
                            , "eqsat FILE DATASET ITER [RULES]: run ITER equality-saturation iterations out-of-core against the lazily loaded e-graph in SQLite FILE. RULES is a builtin rule set name (default, params, simple, constant, basic, fun, merge-only), @FILE with one rule per line ('#' comments), or inline rules separated by ';' (e.g. \"x + 0 -> x; log(exp(x)) <=> x\"). Conditions: \"x / x -> 1 | isNotZero(x)\"."
                            , "eqsat-frontier FILE DATASET ITER [RULES]: re-saturate only the frontier of a lazily loaded e-graph in SQLite FILE. RULES as in eqsat."
                            , "insert FILE DATASET ALG EXPR: insert a single expression into the DB-backed e-graph in FILE, parsing EXPR with algorithm/format ALG (TIR, HL, OPERON, BINGO, GOMEA, PYSR, SBP, EPLEX, NEOGP). An ALG suffix -PARAMS (e.g. TIR-PARAMS) preserves parameter indices: t<N> is exactly Param N (no per-occurrence relabeling), so repeated tN labels stay shared."
                            , "insert-check FILE DATASET ALG EXPR: like insert, but returns \"EID,1\" if the expression already existed or \"EID,0\" if it was new (no fitting)."
                            , "set-fit FILE DATASET EID FITNESS: record the fitness of e-class EID in the fit database."
                            , "stream FILE OP N: stream the enode table by operator through a SQLite cursor, report count and first N matches."
                            , "push-fit FILE DATASET: write fitness/DL metrics into the fit table of the SQLite database FILE."
                            , "refresh-fitness FILE DATASET: overwrite in-memory fitness values with those stored in the fit table of the SQLite database FILE."
                            , "subtrees FILE DATASET N: list all e-class IDs in the best expression tree rooted at N from the SQLite database FILE."
                            , "getNExprs FILE DATASET N EID [off|permutations] [div] [sqr]: get up to N distinct expressions equivalent to e-class EID (enumerated across the e-node alternatives of its sub-classes) from the SQLite database FILE. With 'permutations', also lists the distinct orderings of the children of every sum/product (e.g. x + 2*x + log(x), 2*x + x + log(x), ...), natural order first. 'div' renders Recip factors inside products as division paired with the factor before them (Mul[x, y, Recip z] shown as x * (y / z)), keeping permuted orderings distinct; 'sqr' renders squares as SQR(x) instead of (x ^ 2.0)."
                            , "getNEclasses FILE DATASET N EID: get e-class ID sets for up to N expression variants from EID in the SQLite database FILE."
                            , "canonical-eid FILE DATASET EID: resolve EID to its canonical e-class id after equality saturation."
                            , "canonical-expressions FILE DATASET [N]: list Id,Expression,Size,Key for canonical e-classes (all when N <= 0)."
                            , "fitted-expressions FILE DATASET [N]: list Id,Expression,Fitness,Key for fitted e-classes in the dataset (all when N <= 0)."
                            , "eclass-terminals FILE DATASET EID: list all unique terminals inside e-class EID from the SQLite database FILE."
                            , "getENodeInfo FILE DATASET EID: list the e-nodes of e-class EID as (symbol, arity, cost) from the SQLite database FILE."
                            , "top-pattern FILE DATASET N PATTERN [root] [not] [ci [data FILE]]: top-N expressions matching PATTERN, with wildcard bindings (v0, v1, ...)."
                            , "count-pattern FILE DATASET PATTERN N: count structural pattern matches in top-N expressions from the SQLite database FILE."
                            , "pattern-map FILE DATASET PATTERN N: show wildcard bindings (v0, v1, ...) for each match of PATTERN in top-N expressions."
                            , "extract-pattern FILE DATASET EID: enumerate patterns in a single expression from the SQLite database FILE."
                            , "pattern-instances FILE DATASET N MINSIZE MAXSIZE ROOTSFILE: enumerate root/pattern instances for many e-classes from the SQLite database FILE. ROOTSFILE contains one e-id per line (- = none); N > 0 selects the top-N roots from DATASET when no roots file is given, N = 0 selects all canonical e-classes; MAXSIZE <= 0 means no maximum pattern size."
                            , "distribution-tokens FILE DATASET N: count token frequencies in top-N expressions from the SQLite database FILE."
                            , "profile-data FILE DATASET EID DATAFILE: compute profile-likelihood data (taus, thetas, contours) for e-class EID using DATAFILE and the session loss."
                            , "prediction-data FILE DATASET EID DATAFILE: compute the profile-likelihood 95% prediction interval (x0 varied, other variables at their mean) for e-class EID using DATAFILE and the session loss."
                            , "load FILE: load an e-graph previously persisted in the SQLite database FILE."
                            , "import DBFILE EXPRS: build an e-graph out-of-core directly in the SQLite database DBFILE by streaming the expressions in EXPRS."
                            , "persist FILE: save the current e-graph to the SQLite database FILE."
                            ]

-- Evaluation
--cmd :: Map String ([String] -> Repl ()) -> String -> Repl ()
cmd cmdMap input = do let (cmd':args) = words input
                      case cmdMap Map.!? cmd' of
                        Nothing -> pure $ "Command not found!!!"
                        Just f  -> f args

helpCmd xs = pure $ hlpMap Map.! (head xs)

reggression myCmd dataset testData loss' loadFrom dumpTo parseCSV' parseParams calcDL calcFit varnames =
  reggressionDB myCmd dataset loss' varnames

-- | DB-native path: no binary load/dump, no in-memory EGraph.
-- Commands open their own SQLite connections inside 'run'.
reggressionDB :: String -> String -> String -> [String] -> IO String
reggressionDB myCmd dataset lossStr varnames = do
  let loss = fromJust $ readLoss lossStr
      funs = [ helpCmd
             , topCmd varnames loss
             , distCmd varnames
             , distributionPatternCmd varnames
             , countCmd varnames
             , modularityCmd varnames
             , paretoCmd varnames loss
             , reportCmd varnames
             , optimizeCmd varnames
             , eqSatCmd varnames
             , eqSatFrontierCmd varnames
             , insertCmd varnames
             , insertCheckCmd varnames
             , setFitCmd varnames
             , streamCmd varnames
             , pushFitCmd varnames
             , refreshFitCmd varnames
             , subtreesCmd varnames
             , getNExprsCmd varnames
             , getNEclassesCmd varnames
             , canonicalEidCmd varnames
             , canonicalExprsCmd varnames
             , fittedExprsCmd varnames
             , eclassTerminalsCmd varnames
             , enodeInfoCmd varnames
             , topPatternCmd varnames loss
             , countPatCmd varnames
             , patternMapCmd varnames
             , extractPatCmd varnames
             , patternInstancesCmd varnames
             , distTokensCmd varnames
             , profileDataCmd varnames loss
             , predictionDataCmd varnames loss
             , loadCmd varnames
             , importCmd varnames loss []
             , persistCmd varnames
             ]
      cmdMap = Map.fromList $ Prelude.zip commands funs
  evalStateT (cmd cmdMap myCmd) emptyGraph

-- | Legacy path removed — all commands are now DB-native.

