{-# language OverloadedStrings #-}
{-# language TupleSections #-}
{-# language RankNTypes #-}
{-# language ScopedTypeVariables #-}

module Commands where

import Control.Applicative ((<|>), optional)
import Data.Attoparsec.ByteString.Char8 hiding ( match )
import qualified Data.ByteString.Char8 as B
import Data.Maybe
import Text.Read ( readMaybe )
import Data.IORef ( IORef, newIORef, readIORef, writeIORef, modifyIORef' )
import Data.Monoid (All(..))
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Control.Monad.State.Strict
import Control.Monad ( forM_, filterM, forM, foldM, when )
import Control.Monad.IO.Class ( liftIO )
import Control.Exception ( bracket, bracketOnError, evaluate, try, SomeException, catch )
import Control.DeepSeq (force)
import Data.Char ( toLower, toUpper )
import qualified Data.Map as Map
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet as Set
import qualified Data.Vector.Unboxed as VU
import Data.List ( nub, nubBy, permutations, sort, sortOn, intercalate, isPrefixOf, isSuffixOf )
import Data.Ord (Down(..))
import Data.List.Split ( splitOn )
import Control.Lens (over)

import qualified Data.Text as T

import Data.SRTree
import Data.SRTree.Datasets
import Data.SRTree.Recursion
import Data.SRTree.Eval
import Data.SRTree.Derivative (deriveByParam)
import Data.SRTree.Internal (countNodes, convertProtectedOps)
import Data.SRTree.Print hiding ( printExpr )
import Text.ParseSR (SRAlgs(..), parseSR, parseSRWith, Output(..), showOutput)
import Text.ParseRule (resolveRules)
import qualified Text.ParseRule as PR
import System.Random

import Statistics.Distribution ( ContDistr(quantile) )
import Statistics.Distribution.FDistribution ( fDistribution )
import Statistics.Distribution.StudentT ( studentT )
import System.IO.Unsafe (unsafePerformIO)
import Algorithm.SRTree.Likelihoods
import Algorithm.SRTree.ConfidenceIntervals (CIType(..), PType(..), paramCI, getAllProfiles, getStatsFromModel, predictionCI, getProfile, CI(..), BasicStats(..), getCol, approximateContour, ProfileT(..), maxParamOf, distExtraParams)
import Algorithm.SRTree.Compile (compileTree, EvalTree(..))
import Algorithm.SRTree.NonlinearOpt (minimizeNLL)
import Algorithm.SRTree.AD (ADBackEnd(..))
import Algorithm.SRTree.Utils (invChol, toRowMajor, fromRowMajor)

import Algorithm.EqSat
import Algorithm.EqSat.Egraph
import Algorithm.EqSat.Build
import Algorithm.EqSat.Info
import Algorithm.EqSat.Queries
import Algorithm.EqSat.DB
import Algorithm.EqSat.Simplify hiding (myCost)

import Algorithm.SRTree.ModelSelection
import Algorithm.EqSat.SearchSR hiding (fitnessFun, fitnessFunRep, fitnessMV)

import Data.Binary ( encode, decode )
import qualified Data.ByteString.Lazy as BS

import Database.SQLite3 ( Database, open, close )
import Database.PostgreSQL.LibPQ ( Connection, connectdb, finish )
import Algorithm.EqSat.Storage.SQLite ( saveGraph, saveGraphStructure, loadGraphLazy, loadGraphLazyNoFit, emptyPagedGraph, pushFitFit, pushFitSplit, refreshFitness, flushStore, createSchema, createSchemaStructure, createSchemaFit )
import Algorithm.EqSat.Storage.Postgres ()
import Algorithm.EqSat.Storage.Backend ( SqlBackend, queryDb, runDb, SqlValue(..), sqlToText, sqlToInt, sqlToMaybeDouble )
import Algorithm.EqSat.Storage.Import (importEqs, ImportSummary(..), recordExpressionIndex)
import Algorithm.EqSat.Storage.Stream (streamByOpCount, streamMatchNAry)
import Algorithm.EqSat.Storage.ClassStore (loadFrontierRows)
import Algorithm.EqSat.Storage.Extract (extractBestFromDB, readPage)
import Algorithm.EqSat.Storage.Types (parseTheta, serializeTheta)
import qualified Algorithm.EqSat.Storage.Query as Q

import Util
-- * Parsing

-- top 5 by fitness|mdl [less than 5 params, less than 10 nodes]
data Command  = Top Int Filter Criteria PatStr Bool
              | Distribution FilterDist (Maybe Limit) CriteriaDist Int Int
              | DistTokens Int
              | Modular Int FilterDist Criteria
              -- below these will not be a parsable command
              | Report EClassId ArgOpt Bool
              | Optimize EClassId Int ArgOpt Bool
              | Insert String ArgOpt
              | Subtrees EClassId
                | Pareto Criteria Bool
              | CountPat String
              | ExtractPat EClassId
              | Save String
              | Load String
              | Persist String String String
              | LoadDB String String String
              | DBTop String String String Int [String] [String] Bool (Maybe String) Loss
                  -- fname fitPath ds n varnames filters ci mData loss
              | DBDist String String String Int
              | DBCount String String String
                | DBPareto String String String Bool Bool (Maybe String) Loss
                  -- fname fitPath ds ci byFitness mData loss
                | PushFit String String String
                | RefreshFit String String String
                | DBEqSat String String String Int String
                | DBEqSatFrontier String String String Int String
                | DBInsert String String String String String
                | DBInsertCheck String String String String String
                  -- fname fitPath ds alg expr; returns "eid,existed(0|1)"
                | DBSetFit String String String Int Double
                | DBStream String String String Int
                | DBReport String String String String String Int Bool String -- fname fitPath ds trainPath testPath eid ci lossName
                | DBOptimize String String String String Int Bool String  -- fname fitPath ds dataPath eid ci lossName
                | DBSubtrees String String String Int             -- fname _fitPath ds eid
                | DBGetNExprs String String String Int Int String -- fname _fitPath ds n eid mode
                | DBGetNEclasses String String String Int Int     -- fname _fitPath ds n eid
                | DBCanonicalEid String String String Int         -- fname _fitPath ds eid
                | DBCanonicalExprs String String String Int       -- fname _fitPath ds limit
                | DBFittedExprs String String String Int          -- fname fitPath ds limit
                | DBEClassTerminals String String String Int      -- fname _fitPath ds eid
                | DBENodeInfo String String String Int            -- fname _fitPath ds eid
                | DBTopPattern String String String Int String Bool Bool (Maybe String) Loss
                  -- fname fitPath ds n pattern isRoot negate ci loss
                | DBDistribution String String String Int   -- fname fitPath ds n (top-N bounded)
                | DBModularity String String String Int     -- fname fitPath ds n
                | DBCountPat String String String String Int -- fname fitPath ds pattern n
                | DBPatternMap String String String String Int -- fname fitPath ds pattern n
                | DBExtractPat String String String Int     -- fname fitPath ds eid
                | DBPatternInstances String String String Int Int Int String
                  -- fname fitPath ds n minSize maxSize rootsFile ("-" = none)
                | DBDistTokens String String String Int     -- fname fitPath ds n
                | DBProfileData String String String Int String Loss  -- fname fitPath ds eid dataPath loss
                | DBPredictionData String String String Int String Loss -- fname fitPath ds eid dataPath loss
               | ImportDB String String String String Loss String Bool
               | Import String Loss String Bool
              | EqSatStep Int String ArgOpt -- n rules spec (builtin name, @FILE or inline)
              | GetNExprs Int EClassId String -- n eid mode (off | permutations)
              | GetNEclass Int Int
              | PatternMap String (Maybe Int)
              | EClassTerminals Int

type Filter = EClass -> Bool -- pattern?
type FilterDist = Int -> Bool
data Criteria = ByFitness | ByDL deriving Eq
data CriteriaDist = ByCount | ByAvgFit
data Limit = Limit Int Bool deriving Show
data PatStr = PatStr String Bool | AntiPatStr String Bool | NoPat
type ArgOpt = (Loss, [DataSet], [DataSet])

-- top 10 with <=10|=10 size with <=4 parameters by fitness|dl matching pat
-- report id
-- optimize id
-- insert eq
-- subtrees id
-- distribution with size <=10 limited at 10 asc|dsc
--


parseCmd parser = eitherResult . (`feed` "") . parse parser . putEOL . B.strip

stripSp = many' (char ' ')

parseTop = do n <- decimal
              stripSp
              filters  <- many' parseFilter
              stripSp
              criteria <- fromMaybe ByFitness . listToMaybe <$> many' parseCriteria
              stripSp
              pats' <- many' (parsePattern <|> parseAnti)
              pats <- case pats' of
                        [] -> pure $ NoPat
                        (x:_) -> pure $ x
              stripSp
              ci <- parseWithCI
              pure $ Top n (getAll . mconcat filters) criteria pats ci

parseWithCI = (string "with" >> stripSp >> string "ci" >> pure True) <|> pure False

parseDist = do filters' <- many' parseFilterDist
               let filters = if null filters'
                               then [(\pat -> All $ pat <= 10)]
                               else filters'
               stripSp
               limit   <- listToMaybe <$> many' parseLimit
               stripSp
               by'     <- listToMaybe <$> many' parseCriteriaDL
               stripSp 
               least' <- listToMaybe <$> many' parseLeast
               stripSp 
               top'   <- listToMaybe <$> many' parseTopDist
               let by = case by' of 
                          Nothing -> ByCount
                          Just b  -> b
                   least = case least' of 
                             Nothing -> 1 
                             Just l  -> l 
                   top   = case top' of 
                             Nothing -> 1000
                             Just t  -> t
               pure $ Distribution (getAll . mconcat filters) limit by least top 

parseModular = do n <- decimal
                  stripSp
                  filters' <- many' parseFilterDist
                  let filters = if null filters'
                                  then [(\sz -> All $ sz <= 10)]
                                  else filters'
                  stripSp
                  by'     <- fromMaybe ByFitness . listToMaybe <$> many' parseCriteria
                  pure $ Modular n (getAll . mconcat filters) by'

parsePatternMap = do raw <- B.unpack <$> takeWhile1 (/= '\n')
                     let (patPart, limitPart) = splitLimitedAt raw
                     let limit = case reads (strip limitPart) of
                                   [(n, _)] -> Just (n :: Int)
                                   _        -> Nothing
                     pure $ PatternMap (strip patPart) limit
  where
    strip = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')
    splitLimitedAt [] = ([], "")
    splitLimitedAt s@(c:cs)
      | map toUpper (Prelude.take 10 s) == "LIMITED AT" = ([], drop 10 s)
      | otherwise = let (p, r) = splitLimitedAt cs in (c : p, r)

parseEClassTerminals = EClassTerminals <$> decimal

parseLeast = stringCI "with at least " >> decimal 
parseTopDist = stringCI "from top " >> decimal 

parseCriteriaDL = (stringCI "by count" >> pure ByCount)
              <|> (stringCI "by fitness" >> pure ByAvgFit)

parseFilter = do stringCI "with"
                 stripSp
                 field <- parseSz <|> parseCost <|> parseParams
                 stripSp
                 cmp <- parseCmp
                 stripSp
                 pure (\ec -> All $ cmp (field ec))
parseFilterDist = do stringCI "with"
                     stripSp
                     stringCI "size"
                     stripSp
                     cmp <- parseCmp
                     stripSp
                     pure (\pat -> All $ cmp pat)

parseSz = stringCI "size" >> pure (_size . _info)
parseCost = stringCI "cost" >> pure (_cost . _info)
parseParams = stringCI "parameters" >> pure (mbLen . _theta . _info)
   where
      mbLen [] = 0
      mbLen ps = VU.length $ Prelude.head ps
parseCmp = do op <- parseLEQ <|> parseLT <|> parseEQ <|> parseGEQ <|> parseGT
              stripSp
              n <- decimal
              pure (`op` n)

parseLT  = string "<"  >> pure (<)
parseLEQ = string "<=" >> pure (<=)
parseEQ  = string "="  >> pure (==)
parseGEQ = string ">="  >> pure (>=)
parseGT = string ">" >> pure (>)

-- | Parse a raw filter string like \"size=5\" or \"parameters>2\" into
-- (field, op, value).  Returns Nothing on parse failure.
parseTopFilter :: String -> Maybe (String, String, Int)
parseTopFilter s =
  let (field, rest) = span (\c -> not (elem c ("<=>" :: String))) s
      (op, numStr)  = span (\c -> elem c ("<=>" :: String)) rest
  in case reads numStr of
       [(v, "")] | not (null field) && not (null op) -> Just (field, op, v)
       _ -> Nothing

parsePattern = do stringCI "matching"
                  stripSp
                  b <- option True parseRoot
                  pat <- many' anyChar
                  pure $ PatStr pat b
parseAnti = do stringCI "not matching"
               stripSp
               b <- option True parseRoot
               pat <- many' anyChar
               pure $ AntiPatStr pat b

parseLimit = do stringCI "limited at"
                stripSp
                n <- decimal
                stripSp
                ascOrdsc <- stringCI "asc" <|> stringCI "dsc"
                pure $ Limit n (ascOrdsc == "asc")
parseRoot = do stringCI "root"
               stripSp
               pure False
parseCriteria = parseByFit <|> parseByDL
parseByFit = do stringCI "by fitness"
                pure ByFitness
parseByDL  = do stringCI "by dl"
                pure ByDL

putEOL :: B.ByteString -> B.ByteString
putEOL bs | B.null bs = bs
          | B.last bs == '\n' = bs
          | otherwise         = B.snoc bs '\n'

-- * Pattern parser (shared with srtree's Text.ParseRule)

-- | parses a string representing a pattern expression (e.g. @v0 * x0 + t0@).
-- Pattern variables can also be written as single letters (e.g. @x + 0@).
parsePat :: B.ByteString -> Either String Pattern
parsePat = PR.parsePat

data PrintResults = MultiExprs [(EClassId, IntMap.IntMap (Int, Int))] | SingleExpr EClassId | Counts [(Pattern, (Int, Double))] | SimpleStr String | MultiTrees [Fix SRTree] | MultiClass [[EClassId]] | NoPrint
                  -- deriving (Show)

-- running
run :: Command -> MyEGraph PrintResults

-- | implementation of 'DBEqSat' with a resolved rule set
runDBEqSat :: String -> String -> String -> Int -> String -> [Rule] -> MyEGraph PrintResults
runDBEqSat fname fitPath ds iters rs rules = do
  let split = isSplitPath fname fitPath
  r <- liftIO $ withBackend fname $ \db -> do
        er <- if split
                then loadGraphLazyNoFit db 50000 100000 100000
                else do dsid <- Q.getOrCreateDataset db ds
                        loadGraphLazy db dsid 50000 100000 100000
        case er of
          Left err -> pure (Left err)
          Right eg -> do
            -- cost/best are not persisted: recompute them first so rewrites
            -- operate on valid per-class data (imported DBs carry defaults).
            let go g = execStateT (runEqSat myCost rules iters) g
            eg' <- go eg
            flushStore eg'
            sr <- if split
                    then saveGraphStructure db eg'
                    else do dsid <- Q.getOrCreateDataset db ds
                            saveGraph db dsid eg'
            case sr of
              Left err -> pure (Left ("saveGraph failed: " <> err))
              Right () -> do
                -- a full pass re-saturated everything: clear any frontier marks
                case _classStore eg' of
                  Nothing -> pure ()
                  Just h  -> liftIO (cpsEndFrontier h)
                pure (Right ())
  pure . SimpleStr $ case r of
    Left err -> "db-eqsat failed: " <> err
    Right () -> "db-eqsat applied " <> show iters <> " iteration(s) of '"
                  <> (if null rs then "default" else rs) <> "' on " <> fname


-- | implementation of 'DBEqSatFrontier' with a resolved rule set
runDBEqSatFrontier :: String -> String -> String -> Int -> String -> [Rule] -> MyEGraph PrintResults
runDBEqSatFrontier fname fitPath ds iters rs rules = do
  let split = isSplitPath fname fitPath
  r <- liftIO $ withBackend fname $ \db -> do
        er <- if split
                then loadGraphLazyNoFit db 50000 100000 100000
                else do dsid <- Q.getOrCreateDataset db ds
                        loadGraphLazy db dsid 50000 100000 100000
        case er of
          Left err -> pure (Left err)
          Right eg -> case _classStore eg of
            Nothing -> pure (Left "db-eqsat-frontier requires a paged graph")
            Just h  -> do
              n0 <- length <$> loadFrontierRows db
              liftIO (cpsBeginFrontier h)
              eg' <- execStateT (runEqSat myCost rules iters) eg
              liftIO (cpsEndFrontier h)
              flushStore eg'
              sr <- if split
                      then saveGraphStructure db eg'
                      else do dsid <- Q.getOrCreateDataset db ds
                              saveGraph db dsid eg'
              pure $ case sr of
                Left err -> Left ("saveGraph failed: " <> err)
                Right () -> Right n0
  pure . SimpleStr $ case r of
    Left err -> "db-eqsat-frontier failed: " <> err
    Right n0 -> "db-eqsat-frontier re-saturated " <> show n0
                  <> " frontier class(es) in " <> show iters
                  <> " iteration(s) of '"
                  <> (if null rs then "default" else rs) <> "' on " <> fname


-- | Grid-scan profile for a single parameter.
-- For each grid point, fixes the parameter and re-optimizes nuisance params.
-- Returns (taus, thetas_cols, optTh) where thetas_cols is a list of columns.
-- | Smooth grid-based profile for a single parameter.
-- The theta span is expanded adaptively until |tau| reaches ``tauMax`` at the
-- edges (so the 95% CI at |tau|<=1.96 is always covered and the curve's
-- curvature is visible). At each point the nuisance parameters are re-optimised
-- with ``ctOptimizerFixed``. Emits CSV rows: ``param,tau,theta_0..theta_{k-1},opt``.
gridProfileCSV :: Int -> EvalTree -> Target -> Target -> Int -> [String]
gridProfileCSV k et mle se ix = map row [0 .. nPts - 1]
  where
    nPts  = 61
    mle_ix = mle VU.! ix
    se_ix  = let s = se VU.! ix in if abs s < 1e-12 then 0.05 else s
    nllOpt = ctNLL et mle

    -- dist-aware profile statistic (same as Algorithm.SRTree.ConfidenceIntervals.getProfile):
    -- LeastSquares profiles n*log(MSE/MSE_opt); NLL losses profile 2*(nll - nll_opt).
    nRows = fromIntegral (ctRows et) :: Double
    tauOf nllc = case ctDist et of
      LeastSquares -> let r = max nllc 1e-30 / max nllOpt 1e-30
                      in sqrt (max 0 (nRows * log r))
      _            -> sqrt (max 0 (2 * nllc - 2 * nllOpt))

    tauAt thv = let th     = mle VU.// [(ix, thv)]
                    th_opt = ctOptimizerFixed et ix th
                    nllc   = ctNLL et th_opt
                in signum (thv - mle_ix) * tauOf nllc

    tauMax = 2.0
    fitHalf h
      | tauAt (mle_ix - h) <= -tauMax && tauAt (mle_ix + h) >= tauMax = h
      | h > 200 * se_ix = h
      | otherwise = fitHalf (2 * h)
    half = fitHalf (4 * se_ix)
    lo = mle_ix - half
    hi = mle_ix + half
    dth = (hi - lo) / fromIntegral (nPts - 1)

    row i = let thv    = lo + fromIntegral i * dth
                th_opt = ctOptimizerFixed et ix (mle VU.// [(ix, thv)])
                nllc   = ctNLL et th_opt
                tau    = signum (thv - mle_ix) * tauOf nllc
            in show ix <> "," <> show tau <> ","
               <> intercalate "," [ show (th_opt VU.! c) | c <- [0 .. k - 1] ]
               <> "," <> show mle_ix

-- | Prediction-interval CSV for a single-variable model over a grid of x0.
-- Uses srtree's ``predictionCI`` in PROFILE mode (the model is symbolically
-- rewritten so that parameter 0 is the predicted output, then that parameter is
-- profiled -> an accurate, asymmetric profile-likelihood interval). The band is
-- widened by the residual standard deviation (quadrature) so it is a true
-- prediction interval for new observations. If the profile path fails, it
-- falls back to the Laplace (Hessian) approximation.
-- Returns ``(usedProfile, rows)`` where ``usedProfile`` tells which method was
-- actually used. Rows: ``x0,yhat,lower,upper``.
predictionCSV :: Distribution -> Maybe Target -> Columns -> Target -> Fix SRTree
              -> Target -> BasicStats -> [ProfileT] -> Double -> Columns -> Bool -> (Bool, [String])
predictionCSV dist mYErr xTr yTr tree theta stats profiles sigma xss useProfile =
  (canProf,
   [ show (xgrid VU.! i) <> "," <> show yh <> "," <> show low' <> "," <> show hi'
   | (i, CI yh lo hi) <- zip [0 ..] pis
   , let low' = yh - sqrt ((yh - lo) ^ 2 + (t * sigma) ^ 2)
   , let hi'  = yh + sqrt ((hi - yh) ^ 2 + (t * sigma) ^ 2)
   ])
  where
    -- The first column is the varied variable (x0); it supplies the CSV's
    -- x-axis value. All columns are passed to the model so multi-variable
    -- models can be sliced (other variables fixed by the caller).
    xgrid  = case xss of
               (c : _) -> c
               []      -> VU.empty
    xGrid  = xss
    predFun x = compile x tree theta
    jac x     = [ compile x (deriveByParam p tree) theta | p <- [0 .. VU.length theta - 1] ]
    n         = VU.length xgrid
    k         = VU.length theta
    t         = quantile (studentT . fromIntegral $ max 1 (n - k)) (1 - 0.05 / 2)
    tauMax    = sqrt $ quantile (fDistribution (fromIntegral k)
                                  (fromIntegral (max 1 (n - k)))) 0.99
    -- profFun mirrors srtools/Report.hs: profile param 0 (= the prediction).
    prof estPi th t' =
      let et'    = compileTree dist xTr yTr mYErr t'
          (thOpt, _, _) = minimizeNLL MultiThread (NLL dist) mYErr 100 xTr yTr t' th
          stdErr = _stdErr stats VU.! 0
          p      = unsafePerformIO $ getProfile et' thOpt stdErr tauMax 0
      in (_tau2theta p, _opt p)
    laplacePis = predictionCI (Laplace stats) dist predFun jac (\_ _ _ -> error "n/a")
                               xGrid tree theta 0.05 []
    profPis    = predictionCI (Profile stats profiles) dist predFun jac prof
                               xGrid tree theta 0.05 laplacePis
    -- calcTheta0 can only solve for Param 0 when it does not appear in both
    -- operands of a binary node; otherwise the profile path is impossible and
    -- we must use the Laplace approximation.
    canProf = useProfile && canInvertParam0 tree
    pis = if canProf then profPis else laplacePis

-- | True when @Param 0@ can be solved for from the expression, i.e. it never
-- occurs in both operands of the same binary node. 'calcTheta0' (in srtree)
-- inverts the tree for the prediction profile; when this holds it would hit
-- its \"This shouldn't happen!\" ambiguity case.
canInvertParam0 :: Fix SRTree -> Bool
canInvertParam0 = snd . cata alg
  where
    alg :: SRTree (Bool, Bool) -> (Bool, Bool)
    alg (Param 0)   = (True, True)
    alg (Param _)   = (False, True)
    alg (Var _)     = (False, True)
    alg (Const _)   = (False, True)
    alg (Y _)       = (False, True)
    alg (Uni _ t)   = t
    alg (Bin _ l r) = let (hl, okl) = l
                          (hr, okr) = r
                      in (hl || hr, okl && okr && not (hl && hr))

-- * Profile-likelihood CI helpers shared by the DB commands.

-- | Distribution used for profile-likelihood CIs given the fitting loss
-- (mirrors eggp's mapping): plain least-squares-type losses are profiled with
-- the 'LeastSquares' statistic; an @NLL@ loss profiles with its distribution.
ciDistOf :: Loss -> Distribution
ciDistOf (NLL d)     = d
ciDistOf MSE         = LeastSquares
ciDistOf LOG10       = LeastSquares
ciDistOf MAE         = LeastSquares
ciDistOf MAPE        = LeastSquares
ciDistOf (Pinball _) = LeastSquares

-- | Distinct parameter indices of a tree in left-to-right first-seen order.
paramIndicesOf :: Fix SRTree -> [Int]
paramIndicesOf = nub . cata alg
  where alg :: SRTree [Int] -> [Int]
        alg (Param ix)  = [ix]
        alg (Var _)     = []
        alg (Const _)   = []
        alg (Y _)       = []
        alg (Uni _ t)   = t
        alg (Bin _ l r) = l <> r

-- | Prepare (tree, warm-start theta) for CI computation under @dist@. The
-- tree is relabeled to contiguous 0-based parameters (ties preserved) and the
-- warm-start theta has length @nP + extras@. The stored theta is indexed by
-- 'Param' index but can be stale (the class's best expression may have
-- changed after fitting), so it is used as a warm start only when it is
-- compatible; the MLE is re-optimized before profiling anyway.
prepTreeTheta :: Fix SRTree -> Distribution -> VU.Vector Double -> (Fix SRTree, VU.Vector Double)
prepTreeTheta tree0 dist theta0 = (tree, warm)
  where
    tree   = relabelParamsOrder tree0
    nP     = maxParamOf tree + 1
    extras = distExtraParams dist
    k      = nP + extras
    pis    = paramIndicesOf tree0
    warm
      | VU.null theta0                 = VU.replicate k 0
      | VU.length theta0 == k          = theta0
      | VU.length theta0 == nP         = theta0 VU.++ VU.replicate extras 0
      -- pis is empty for parameter-free expressions: `maximum []` would throw
      -- when a stale non-empty theta is stored for such a class. When there
      -- are no params the comprehension below yields [], keeping only extras.
      | VU.length theta0 > maximum (negate 1 : pis) =
          VU.fromList [theta0 VU.! ix | ix <- pis] VU.++ VU.replicate extras 0
      | otherwise                      = VU.replicate k 0

-- | Re-optimize theta via NLopt from a warm start plus random restarts,
-- returning the best (lowest ctNLL) theta found.
mleWithRestarts :: EvalTree -> Target -> Int -> IO Target
mleWithRestarts et warm nRestarts = do
  let optimizer  = ctOptimizer et
      storedOpt  = optimizer warm
      storedNll  = ctNLL et storedOpt
      k          = VU.length warm
  restarts <- mapM (\_ -> do
              theta0 <- VU.replicateM k (randomRIO (-5.0, 5.0))
              let tOpt = optimizer theta0
              pure (ctNLL et tOpt, tOpt)) [1 .. nRestarts]
  let (bestNll, bestTheta) = minimum restarts
  pure $ if storedNll < bestNll then storedOpt else bestTheta

-- | Profile-likelihood CIs @(lower, upper)@ for the tree parameters of a
-- fitted expression. The stored theta is used as a warm start when
-- compatible; the MLE is re-optimized (with random restarts) before
-- profiling, so stale stored thetas still yield valid CIs. Auxiliary loss
-- parameters (e.g. Gaussian's noise) are excluded from the result.
profileCIsFor :: Loss -> Maybe Target -> Columns -> Target -> Fix SRTree -> VU.Vector Double
              -> IO (Either String [(Double, Double)])
profileCIsFor loss mYErr xTr yTr tree0 theta0
  | nP == 0   = pure (Left "expression has no parameters to profile")
  | otherwise = do
      mleTheta <- mleWithRestarts et warm 10
      let stats    = getStatsFromModel dist mYErr xTr yTr tree mleTheta
          nSamples = VU.length yTr
      profiles <- getAllProfiles Bates et mleTheta (_stdErr stats) [] 0.05
      let ciVals = paramCI (Profile stats profiles) nSamples mleTheta 0.05
          pairs  = [ (l, h) | CI _ l h <- Prelude.take nP ciVals ]
      pure (Right pairs)
  where
    dist         = ciDistOf loss
    (tree, warm) = prepTreeTheta tree0 dist theta0
    nP           = maxParamOf tree + 1
    et           = compileTree dist xTr yTr mYErr tree

-- | CSV cells for CI pairs, padded with empty cells up to @nP@ parameters.
ciCells :: Int -> [(Double, Double)] -> [String]
ciCells nP pairs =
  concat [ [show l, show h] | (l, h) <- pairs ] <> Prelude.replicate (2 * (nP - length pairs)) ""

-- | Effective fit DB path. An empty argument means legacy combined mode: fit
-- lives in the egraph DB itself.
effectiveFitPath :: String -> String -> String
effectiveFitPath fname fitPath = if null fitPath then fname else fitPath

-- | Whether the fit data lives in a different DB from the structure.
isSplitPath :: String -> String -> Bool
isSplitPath fname fitPath = not (null fitPath) && fitPath /= fname

run (Top n filters criteria NoPat ci) = do
   let getFun = if criteria == ByFitness then getTopFitEClassThat else getTopDLEClassThat
   ids <- getFun n filters
   pure $ MultiExprs $ [(i, IntMap.empty) | i <- reverse ids]

run (Top n filters criteria withPat ci) = do
   let (pat', getFun, isParents) =
          case withPat of
            PatStr p parent     -> (p, if criteria == ByFitness then getTopFitEClassIn else getTopDLEClassIn, parent)
            AntiPatStr p parent -> (p, if criteria == ByFitness then getTopFitEClassNotIn else getTopDLEClassNotIn, parent)

   let etree = parsePat $ B.pack pat'
   case etree of
     Left _ -> pure . SimpleStr $ "no parse for " <> pat'
     Right pat -> do
        ecs' <- (Prelude.map fromLeft . Prelude.filter isLeft . Prelude.map snd) <$> match pat

        ecs  <- Prelude.mapM canonical ecs'
                          >>= removeNotTrivial (lenPat pat)
                          >>= getParents isParents filters
        let ecsSet = IntSet.fromList ecs
            -- ecsSet' = IntSet.fromList ecs'
            -- allSet = ecsSet -- <> ecsSet'
        ids  <- getFun n filters ecs -- (IntSet.toList ecsSet) -- (nub $ ecs <> ecs')
        pure . MultiExprs $ [(i, IntMap.empty) | i <- reverse (nub ids)]
        -- printSimpleMultiExprs isCLI (reverse $ nub ids)

run (Distribution pSz mLimit by least top) = do
  ee <- IntSet.toList . IntSet.fromList <$> getTopFitEClassThat top (const True) -- getAllEvaluatedEClasses
  allPats <- getAllPatternsFrom pSz Map.empty ee
  let (n, isAsc) = case mLimit of
                     Nothing -> (Map.size allPats, True)
                     Just (Limit sz asc) -> (sz, asc)
      predCount = (if isAsc then fst else negate . fst) . snd
      predAvgFit = (if isAsc then snd else negate . snd) . snd
  pure . Counts $ (Prelude.take n
                   $ case by of 
                       ByCount -> sortOn predCount
                       ByAvgFit -> sortOn predAvgFit
                   $ Map.toList
                   $ Map.filterWithKey (\k (v,_) -> v >= least && k /= VarPat 'A' && pSz (lenPat k))
                   allPats)
                       {-
  printMultiCounts isCLI (Prelude.take n
                   $ case by of 
                       ByCount -> sortOn predCount
                       ByAvgFit -> sortOn predAvgFit
                   $ Map.toList
                   $ Map.filterWithKey (\k (v,_) -> v >= least && k /= VarPat 'A' && pSz (lenPat k))
                   allPats)
                   -}

run (Modular n pSz criteria) = do
  let getFun = if criteria == ByFitness then getTopFitEClassIn else getTopDLEClassIn
  evaluated <- getAllEvaluatedEClasses
  ecm <- forM evaluated $ \ec -> do m <- mapOfNames pSz <$> extractEClassList ec
                                    pure (ec, m)
  ids'  <- reverse . nub <$> (getFun n (const True)
        $ Prelude.map fst
        $ Prelude.filter (\(ec, m) -> not $ IntMap.null m) ecm)
  ids <- mapM canonical ids'
  let myM = IntMap.fromList ecm

  pure . MultiExprs $ [(myId, myM IntMap.! myId) | myId <- ids]


run (Report eid (dist, trainData, testData) ci) = do
  eid' <- canonical eid
  pure . SingleExpr $ eid'

run (Optimize eid nIters (dist, trainDatas, testData) ci) = do
   t <- relabelParams <$> getBestExpr eid
   --(f, thetas) <- fitnessMV False 1 nIters dist (Prelude.zip trainDatas testData) t
   let dataTrainsVals = Prelude.zip trainDatas testData
   response <- forM dataTrainsVals $ \(dt, dv) -> fitnessFunRep nIters dist dt t
   let f = Prelude.minimum (Prelude.map fst response)
       thetas = Prelude.map snd response
   insertFitness eid f thetas
   let mdl_train  = Prelude.maximum $ Prelude.map (\(theta, (x, y, mYErr)) -> mdlMetric dist mYErr x y theta t) $ Prelude.zip thetas trainDatas
   insertDL eid mdl_train
   pure . MultiExprs $ [(eid, IntMap.empty)]
   --printSimpleMultiExprs isCLI [eid]

run (Insert expr argOpt) = do
  let etree = parseSR TIR "" False $ B.pack expr
  case etree of
    Left _     -> pure . SimpleStr $ "no parse for " <> expr
    Right tree -> do eid <- fromTree myCost tree
                     run (Optimize eid 100 argOpt False)

run (Subtrees eid') = do
   eid <- canonical eid'
   isValid <- gets ((IntMap.member eid) . _eClass)
   if isValid
     then do ids <- getAllChildBestEClassesRep eid
             pure . MultiExprs $ [(i, IntMap.empty) | i <- ids]
             --printSimpleMultiExprs isCLI ids
     else pure . SimpleStr $ "Invalid id."

run (Pareto crit ci) = do
   maxSize <- gets (fst . IntMap.findMax . _sizeFitDB . _eDB)
   ecs <- case crit of
            ByFitness -> getParetoEcsUpTo 1 maxSize
            ByDL      -> getParetoDLEcsUpTo 1 maxSize
   pure . MultiExprs $ [(i, IntMap.empty) | i <- ecs]

run (CountPat spat) = do
  let etree = parsePat $ B.pack spat
  case etree of
    Left _     -> pure . SimpleStr $ "no parse for " <> spat
    Right pat  -> do (p, cnt) <- countPattern pat
                     pure . SimpleStr $ spat <> " appears in " <> show cnt <> " equations."
                     --if isCLI
                     --   then do io $ putStrLn $ spat <> " appears in " <> show cnt <> " equations."
                     --           pure ""
                     --   else pure $ spat <> " appears in " <> show cnt <> " equations."

run (Save fname) = do
  eg <- get
  lift $ BS.writeFile fname (encode eg)
  pure NoPrint

run (Load fname) = do
  eg <- lift $ BS.readFile fname
  put (decode eg)
  pure NoPrint

-- * SQLite-backed commands

run (Persist fname fitPath ds) = do
  eg <- get
  let fp = effectiveFitPath fname fitPath
  r  <- liftIO $
    if not (isSplitPath fname fitPath)
      then withBackend fname $ \db -> do
             dsid <- Q.getOrCreateDataset db ds
             saveGraph db dsid eg
      else
        withBackend fname $ \egdb ->
          withBackend fp $ \fitdb -> do
            re <- saveGraphStructure egdb eg
            case re of
              Left err -> pure (Left err)
              Right () -> do
                dsid <- Q.getOrCreateDatasetFit fitdb ds
                pushFitSplit egdb fitdb dsid eg
                pure (Right ())
  pure . SimpleStr $ case r of
    Left err -> "persist failed: " <> err
    Right () -> "e-graph persisted to " <> fname
                  <> (if isSplitPath fname fitPath then " (fit: " <> fp <> ")" else "")

run (LoadDB fname fitPath ds) = do
  -- NB: keep the DB connection alive.  loadGraphLazy builds a paged
  -- e-graph whose 'EClassPageStore' references this very connection, so closing
  -- it (as 'withBackend' does) would leave the graph pointing at a dead
  -- connection and every later page read (e.g. recalculateBestAllStream ->
  -- allKeys -> allPages, or flushGraphStore) would crash with SQLITE_MISUSE.
  -- bracketOnError closes only on failure; on success the connection is owned
  -- by the e-graph (via '_classStore') and is finalised when the graph is
  -- replaced/GC'd.
  let fp = effectiveFitPath fname fitPath
  r <- liftIO $ withBackendKeepOpen fname $ \db ->
         if not (isSplitPath fname fitPath)
           then do dsid <- Q.getOrCreateDataset db ds
                   loadGraphLazy db dsid 50000 100000 100000
           else do
             er <- loadGraphLazyNoFit db 50000 100000 100000
             case er of
               Left err -> pure (Left err)
               Right eg -> withBackend fp $ \fitDb -> do
                 dsid <- Q.getOrCreateDatasetFit fitDb ds
                 refreshFitness fitDb dsid eg
  case r of
    Left err -> pure . SimpleStr $ "db-load failed: " <> err
    Right eg -> do
      put eg
      -- best/cost are not persisted in the db: recompute the
      -- cost-minimal best for every e-class (the database holds
      -- arbitrary nodes otherwise, which can explode when
      -- expanded for printing/pattern matching). This streams each
      -- class through the paged store and stays memory-bounded.
      recalculateBestAllStream myCost
      flushGraphStore
      pure (SimpleStr ("e-graph loaded from " <> fname
                        <> (if isSplitPath fname fitPath then " (fit: " <> fp <> ")" else "")))

run (DBTop fname fitPath ds n varnames rawFilters ci mData loss) = do

  -- Parse filter strings into structured (field, op, value) triples
  let filters = mapMaybe parseTopFilter rawFilters
      hasCostFilter = any (\(f,_,_) -> f == "cost") filters
      sqlFilters    = filter (\(f,_,_) -> f /= "cost") filters
      costFilters   = [ (op, v) | ("cost", op, v) <- filters ]
      -- Over-fetch when cost filter is present (post-filter in Haskell).
      -- Use larger multiplier when cost is the only filter (no SQL-pushable filters),
      -- since top-by-fitness expressions tend to be complex.
      -- Note: cost-only filters may return fewer results than requested because
      -- low-cost expressions tend to have low fitness and are far down the ranking.
      -- Combine cost with size/parameters for best results.
      fetchN = if hasCostFilter
               then if null sqlFilters then n * 100 else n * 5
               else n

  -- Get dataset ID and top-N from fit DB (with SQL filters if any)
  (dsid, top) <- liftIO $ withBackend fitPath $ \fitDb -> do
    dsid <- Q.getOrCreateDatasetFit fitDb ds
    top  <- if null sqlFilters
            then Q.topN fitDb dsid fetchN
            else Q.topNFiltered fitDb dsid fetchN sqlFilters
    pure (dsid, top)

  -- Extract expression trees from egraph DB (needs cstore_page)
  -- Also compute cost for cost post-filtering (cost not stored in page blobs)
  results <- liftIO $ withBackend fname $ \egDb ->
    forM top $ \(eid, fit) -> do
      mTree <- extractBestFromDB egDb eid
      let mCost = if hasCostFilter
                  then case mTree of
                         Nothing -> Nothing
                         Just tree -> Just (cata myCost tree)
                  else Nothing
      pure (eid, fit, mTree, mCost)

  -- Apply cost post-filter and take N
  let costMatch :: (EClassId, Double, Maybe (Fix SRTree), Maybe Int) -> Bool
      costMatch (_, _, _, mCost) = case costFilters of
        [] -> True
        _  -> case mCost of
                Nothing -> False
                Just c  -> all (\(op, v) -> cmpOp op c v) costFilters
      cmpOp "<"  a b = a < b
      cmpOp "<=" a b = a <= b
      cmpOp "="  a b = a == b
      cmpOp ">=" a b = a >= b
      cmpOp ">"  a b = a > b
      cmpOp _    _ _ = True
      filtered = if hasCostFilter
                 then Prelude.take n $ filter costMatch results
                 else Prelude.take n results

  -- For CI, read theta from fit DB
  thetaMap <- if ci && not (null filtered)
    then liftIO $ withBackend fitPath $ \fitDb -> do
      let eids = map (\(eid,_,_,_) -> eid) filtered
          inClause = "(" <> T.pack (intercalate "," (map show eids)) <> ")"
      thRows <- queryDb fitDb
        ("SELECT eid, theta FROM dataset_fit WHERE dataset_id = ? AND eid IN " <> inClause)
        [SqlInteger (fromIntegral dsid)]
      pure [ (sqlToInt e, sqlToText t) | [e, t] <- thRows ]
    else pure []

  -- Load dataset for CI computation if requested
  mDataLoaded <- case (ci, mData) of
    (True, Just dataPath) -> do
      ((xTr, yTr, _, _), (mYErr, _), _, _) <- liftIO $ loadDataset dataPath True
      pure $ Just (xTr, yTr, mYErr)
    _ -> pure Nothing

  case (ci, mDataLoaded) of
    (True, Nothing) ->
      pure . SimpleStr $ "top: CI requires a data file (use 'with ci data FILE')"
    _ -> do
      rows <- forM filtered $ \(eid, fit, mTree, _) ->
        case mTree of
          Nothing -> pure (show eid <> ",<extraction failed>," <> show fit, 0, [])
          Just tree -> do
            let t    = showExpr tree
                base = intercalate "," [show eid, t, show fit]
            ciPairs <- case mDataLoaded of
              Just (xTr, yTr, mYErr) -> do
                let thetaText = lookup eid thetaMap
                    theta = case thetaText of
                      Nothing -> VU.empty
                      Just th -> case parseTheta (T.unpack th) of
                        []    -> VU.empty
                        (v:_) -> v
                liftIO $ profileCIsFor loss mYErr xTr yTr tree theta
              Nothing -> pure (Right [])
            pure $ case ciPairs of
              Left _   -> (base, 0, [])
              Right ps -> (base, length ps, ps)
      -- pad every row to the widest parameter count so the CSV stays rectangular
      let maxP  = maximum (0 : [nP | (_, nP, _) <- rows])
          ciHdr = concat [ ",ci_param_lower_" <> show i <> ",ci_param_upper_" <> show i
                         | i <- [0 .. maxP - 1] ]
          header = "Id,Expression,Fitness" <> if ci then ciHdr else ""
          body = [ base <> (if ci && maxP > 0 then "," <> intercalate "," (ciCells maxP ps) else "")
                 | (base, _, ps) <- rows ]
      pure . SimpleStr $ intercalate "\n" (header : body)
run (DBDist fname fitPath ds n) = do
  r <- liftIO $ withBackend fitPath $ \db -> do
         dsid <- Q.getOrCreateDataset db ds
         Q.distributionCounts db dsid n
  pure . SimpleStr . intercalate "\n" $ ("Size,Count" : [show s <> "," <> show c | (s, c) <- r])

run (DBCount fname fitPath op) = do
  c <- liftIO $ withBackend fname $ \db -> Q.countPattern db (T.pack op)
  pure . SimpleStr $ "e-classes containing " <> op <> ": " <> show c

run (DBPareto fname fitPath ds ci byFitness mData loss) = do
  r <- liftIO $ withBackend fitPath $ \db -> do
         dsid <- Q.getOrCreateDataset db ds
         if byFitness
           then do pts <- Q.paretoBySize db dsid
                   pure [(eid, f, fromIntegral s) | (eid, f, s) <- pts]
           else Q.pareto db dsid

  -- Load dataset for CI computation if requested
  mDataLoaded <- case (ci, mData) of
    (True, Just dataPath) -> do
      ((xTr, yTr, _, _), (mYErr, _), _, _) <- liftIO $ loadDataset dataPath True
      pure $ Just (xTr, yTr, mYErr)
    _ -> pure Nothing

  case (ci, mDataLoaded) of
    (True, Nothing) ->
      pure . SimpleStr $ "pareto: CI requires a data file (use 'with ci data FILE')"
    _ -> do
      let eids = [eid | (eid, _, _) <- r]
      -- DB-native extraction + stored theta (no in-memory graph needed)
      trees <- if ci
        then liftIO $ withBackend fname $ \egDb -> forM eids (\eid -> extractBestFromDB egDb eid)
        else pure (Prelude.replicate (length eids) Nothing)
      thetaMap <- if ci && not (null eids)
        then liftIO $ withBackend fitPath $ \fitDb -> do
          dsid <- Q.getOrCreateDatasetFit fitDb ds
          let inClause = "(" <> T.pack (intercalate "," (map show eids)) <> ")"
          thRows <- queryDb fitDb
            ("SELECT eid, theta FROM dataset_fit WHERE dataset_id = ? AND eid IN " <> inClause)
            [SqlInteger (fromIntegral dsid)]
          pure [ (sqlToInt e, sqlToText t) | [e, t] <- thRows ]
        else pure []
      rows <- forM (Prelude.zip3 r trees [lookup e thetaMap | e <- eids]) $
        \((eid, f, s), mTree, mTh) -> do
          let base = intercalate "," [show eid, show f, show s]
          case (ci, mDataLoaded, mTree) of
            (True, Just (xTr, yTr, mYErr), Just tree) -> do
              let theta = case mTh of
                    Nothing -> VU.empty
                    Just th -> case parseTheta (T.unpack th) of
                      []    -> VU.empty
                      (v:_) -> v
              ciPairs <- liftIO $ profileCIsFor loss mYErr xTr yTr tree theta
              pure $ case ciPairs of
                Left _   -> (base, 0, [])
                Right ps -> (base, length ps, ps)
            _ -> pure (base, 0, [])
      let maxP  = maximum (0 : [nP | (_, nP, _) <- rows])
          ciHdr = concat [ ",ci_param_lower_" <> show i <> ",ci_param_upper_" <> show i
                         | i <- [0 .. maxP - 1] ]
          header = (if byFitness then "Id,Fitness,Size" else "Id,Fitness,DL")
                     <> if ci then ciHdr else ""
          body = [ base <> (if ci && maxP > 0 then "," <> intercalate "," (ciCells maxP ps) else "")
                 | (base, _, ps) <- rows ]
      pure . SimpleStr $ intercalate "\n" (header : body)

run (PushFit fname fitPath ds) = do
  eg <- get
  let fp = effectiveFitPath fname fitPath
  if isSplitPath fname fitPath
    then liftIO $ withBackend fname $ \egdb ->
           withBackend fp $ \fitdb -> do
             dsid <- Q.getOrCreateDatasetFit fitdb ds
             pushFitSplit egdb fitdb dsid eg
    else liftIO $ withBackend fp $ \db -> do
           dsid <- Q.getOrCreateDatasetFit db ds
           pushFitFit db dsid eg
  pure . SimpleStr $ "dataset_fit table written to " <> fp

run (RefreshFit fname fitPath ds) = do
  eg <- get
  let fp = effectiveFitPath fname fitPath
  r  <- liftIO $ withBackend fp $ \db -> do
         dsid <- Q.getOrCreateDatasetFit db ds
         refreshFitness db dsid eg
  case r of
    Left err -> pure . SimpleStr $ "db-refresh-fitness failed: " <> err
    Right eg' -> do put eg'
                    rebuildAllRanges
                    pure (SimpleStr ("fitness refreshed from " <> fp))

-- | Run equality saturation entirely against a lazily loaded (out-of-core) graph.
-- The e-graph stays paged: only the structural indexes are resident, every
-- e-class body is streamed through the store, and class bodies never all live in
-- memory at once. The rewritten graph is written back with 'saveGraph'.
run (DBEqSat fname fitPath ds iters rs) = do
  erules <- liftIO $ resolveRules rs
  case erules of
    Left err    -> pure . SimpleStr $ "db-eqsat failed: " <> err
    Right rules -> runDBEqSat fname fitPath ds iters rs rules

-- | Re-saturate only the frontier: e-classes that have been created or merged
-- since the last re-saturation pass (tracked by the write-through into the
-- @frontier@ table). The matcher's candidate roots are restricted to the
-- frontier, so unchanged parts of the graph are not re-worked. Clears the
-- frontier afterwards. O(1) memory, paged. The pure in-memory eggp loop and a
-- full 'dbEqSat' are unaffected.
run (DBEqSatFrontier fname fitPath ds iters rs) = do
  erules <- liftIO $ resolveRules rs
  case erules of
    Left err    -> pure . SimpleStr $ "db-eqsat-frontier failed: " <> err
    Right rules -> runDBEqSatFrontier fname fitPath ds iters rs rules

-- | Insert an expression (returns the root e-class id). See 'dbInsertImpl'.
run (DBInsert fname fitPath ds alg expr) = do
  r <- dbInsertImpl fname fitPath ds alg expr
  pure . SimpleStr $ case r of
    Left err      -> "db-insert failed: " <> err
    Right (eid,_) -> show eid

-- | Like 'DBInsert', but also reports whether the expression already existed:
-- \"EID,1\" when the root e-class was already in the graph, \"EID,0\" when it
-- was created by this call. No fitting/evaluation is performed.
run (DBInsertCheck fname fitPath ds alg expr) = do
  r <- dbInsertImpl fname fitPath ds alg expr
  pure . SimpleStr $ case r of
    Left err -> "db-insert failed: " <> err
    Right (eid, existed) ->
      show eid <> "," <> (if existed then "1" else "0")

-- | Set the fitness of a single e-class in @dataset_fit@, so a newly-inserted
-- DB expression (see 'DBInsert') can be ranked by the query layer once the eggp
-- loop has evaluated it. Writes only that class's row (structure untouched).
run (DBSetFit fname fitPath ds eid fit) =
  let fp = effectiveFitPath fname fitPath
  in liftIO $ withBackend fp $ \db -> do
    dsid <- Q.getOrCreateDatasetFit db ds
    Q.writeDatasetFit db dsid eid (Just fit) Nothing "" 0
    pure (SimpleStr ("db-set-fit " <> show eid <> " <- " <> show fit))

run (Import fname dist varnames params) = do
  importCSV dist fname varnames params
  pure NoPrint

-- | PoC: stream the @enode@ table by operator through a SQLite cursor and
-- report the total count and the first @budget@ matched e-classes. Used to
-- measure that streaming matching is O(1) memory vs the in-RAM pattern trie.
run (DBStream fname fitPath op budget) = do
  r <- liftIO $ do
    db <- open (T.pack fname)
    n  <- streamByOpCount db (T.pack op)
    ms <- streamMatchNAry db (T.pack op) budget
    close db
    pure (n, ms)
  pure . SimpleStr $ "count=" <> show (fst r) <> " matches=" <> show (length (snd r))

-- | DB-native report: extract the best expression from the DB for a single
-- e-class, show its canonical ID, expression, and fitness. No in-memory graph.
run (DBReport fname fitPath ds trainPath testPath eid ci lossName) = do
  -- canonical id
  canonical <- liftIO $ withBackend fname $ \db -> do
    rows <- queryDb db "SELECT canonical FROM eclass WHERE eid = ?"
                      [SqlInteger (fromIntegral eid)]
    case rows of
      [[SqlInteger c]] -> pure (fromIntegral c :: Int)
      _                -> pure eid

  -- extract expression from DB
  mTree <- liftIO $ withBackend fname $ \db -> extractBestFromDB db eid

  -- fitness + theta from the dataset's fit table
  (mFit, thetaText) <- liftIO $ withBackend fitPath $ \fitDb -> do
    dsid <- Q.getOrCreateDatasetFit fitDb ds
    rows <- queryDb fitDb
      "SELECT fitness, dl, size, theta FROM dataset_fit WHERE dataset_id = ? AND eid = ?"
      [SqlInteger (fromIntegral dsid), SqlInteger (fromIntegral eid)]
    case rows of
      [[f, d, s, th]] -> pure (Just (sqlToMaybeDouble f, sqlToMaybeDouble d, sqlToInt s), sqlToText th)
      _                -> pure (Nothing, "")

  -- load the training dataset data (from its file path) for the metrics and CI
  mData <- liftIO $ do
    datasets <- Prelude.mapM (flip loadDataset True) (words trainPath)
    case datasets of
      (((xTr, yTr, _, _), (mYErr, _), _, _) : _) -> pure $ Just (xTr, yTr, mYErr)
      _ -> pure Nothing

  -- load the test dataset (if provided) for the Test column
  mTestData <- liftIO $ if testPath == "-" || null testPath
    then pure Nothing
    else do
      datasets <- Prelude.mapM (flip loadDataset True) (words testPath)
      case datasets of
        (((xTe, yTe, _, _), (mYErrTe, _), _, _) : _) -> pure $ Just (xTe, yTe, mYErrTe)
        _ -> pure Nothing

  let dist = ciDistOf loss
      loss = fromMaybe (NLL Gaussian) (readLoss lossName)
      theta = case parseTheta (T.unpack thetaText) of [] -> VU.empty; (v:_) -> v
      thetaStr = intercalate ", " (Prelude.map show (VU.toList theta))
      treeStr  = maybe "<extraction failed>" showExpr mTree
      numNodes = maybe 0 (countNodes . convertProtectedOps) mTree
      py       = maybe "NA" showPython mTree
      fitStr   = case mFit of
        Nothing -> "NA"
        Just (f, _, _) -> maybe "NA" show f
      metsOf mData' = case (mTree, mData') of
        (Just tr, Just (x, y, e)) ->
          let t = relabelParams tr
          in ( mseMetric x y t theta
             , r2Metric x y t theta
             , nllMetric loss e x y t theta
             , mdlMetric loss e x y theta t )
        _ -> (0, 0, 0, 0)
      (mseTr, r2Tr, nllTr, mdlTr) = metsOf mData
      (mseTe, r2Te, nllTe, mdlTe) = metsOf mTestData
      -- fitness == -loss (the same objective 'optimize' stored for training);
      -- for the test set use the raw loss on the test data.
      fitTe = case mTestData of
        Just (_, yTe, _) | not (null testPath) && testPath /= "-" && VU.length yTe > 0
          -> show (- nllTe)
        _ -> ""
      fmt d = if testPath == "-" || null testPath then "" else show d
      mainRows =
        "Info,Training,Test\n"
        <> "Id," <> show canonical <> ",\n"
        <> "Expr,\"" <> treeStr <> "\",\n"
        <> "Numpy,\"" <> py <> "\",\n"
        <> "Nodes," <> show numNodes <> ",\n"
        <> "params,\"" <> thetaStr <> "\",\n"
        <> "Fitness," <> fitStr <> "," <> fitTe <> "\n"
        <> "MSE," <> show mseTr <> "," <> fmt mseTe <> "\n"
        <> "R^2," <> show r2Tr <> "," <> fmt r2Te <> "\n"
        <> "nll," <> show nllTr <> "," <> fmt nllTe <> "\n"
        <> "DL," <> show mdlTr <> "," <> fmt mdlTe <> "\n"

  -- CI (profile likelihood) rows appended when requested
  ciStr <- case (ci, mTree, mData) of
    (True, Just tr, Just (xTr, yTr, mYErr)) -> do
      ciPairs <- liftIO $ profileCIsFor loss mYErr xTr yTr tr theta
      pure $ case ciPairs of
        Left _   -> ""
        Right ps ->
          let rows = [ "ci_param_lower_" <> show i <> "," <> show l <> ","
                     | (i, (l, _)) <- zip [0..] ps ]
                  <> [ "ci_param_upper_" <> show i <> "," <> show u <> ","
                     | (i, (_, u)) <- zip [0..] ps ]
          in if null rows then "" else "\n" <> intercalate "\n" rows
    _ -> pure ""

  pure . SimpleStr $ mainRows <> ciStr

-- | DB-native profile data: compute profile likelihood for each parameter
-- and return the raw spline data (taus, thetas) plus pairwise contours.
-- Output format: two CSV sections separated by a blank line.
-- Section 1 (profile data): param,tau,theta_0,...,theta_k,opt
-- Section 2 (contour data): i,j,theta_i,theta_j
run (DBProfileData fname fitPath ds eid dataPath loss) = do
  -- Extract expression from DB
  mTree <- liftIO $ withBackend fname $ \db -> extractBestFromDB db eid

  case mTree of
    Nothing -> pure . SimpleStr $ "extraction failed for e-class " <> show eid
    Just tree0 -> do
      -- Get theta from fit DB
      thetaText <- liftIO $ withBackend fitPath $ \fitDb -> do
        dsid <- Q.getOrCreateDatasetFit fitDb ds
        rows <- queryDb fitDb
          "SELECT theta FROM dataset_fit WHERE dataset_id = ? AND eid = ?"
          [SqlInteger (fromIntegral dsid), SqlInteger (fromIntegral eid)]
        case rows of
          [[th]] -> pure (sqlToText th)
          _      -> pure ""

      let theta0 = case parseTheta (T.unpack thetaText) of
            []    -> VU.empty
            (v:_) -> v
          dist = ciDistOf loss
          (tree, theta) = prepTreeTheta tree0 dist theta0

      if maxParamOf tree < 0
        then pure . SimpleStr $ "expression has no parameters, cannot profile"
        else do
          -- Load dataset
          ((xTr, yTr, _, _), (mYErr, _), _, _) <- liftIO $ loadDataset dataPath True
          let nSamples = VU.length yTr
              kTree = maxParamOf tree + 1
              thetaProf = theta
              et = compileTree dist xTr yTr mYErr tree

          -- Find correct MLE via random restarts (the stored theta can be
          -- stale relative to the current best expression)
          mOptTheta <- liftIO $ Control.Exception.try $ mleWithRestarts et thetaProf 10

          case mOptTheta of
            Left (ex :: SomeException) -> pure . SimpleStr $ "MLE optimization failed: " ++ show ex
            Right mleTheta -> do
              -- Get standard errors from Hessian at MLE
              let stdErrsMle = _stdErr $ getStatsFromModel dist mYErr xTr yTr tree mleTheta

              -- Run Bates profiling with correct MLE
              mBatesProfiles <- liftIO $ Control.Exception.try $
                getAllProfiles Bates et mleTheta stdErrsMle [] 0.05

              case mBatesProfiles of
                Left (ex :: SomeException) -> pure . SimpleStr $ "Bates profiling failed: " ++ show ex
                Right batesProfiles -> do
                  let -- Take only tree-parameter profiles (for CI / contours)
                      batesTreeProfiles = Prelude.take kTree batesProfiles
                      nTreeProfs = length batesTreeProfiles

                      -- Section 1: smooth grid-based profile per parameter
                      gridProfileLines =
                        concatMap (gridProfileCSV nTreeProfs et mleTheta stdErrsMle)
                                  [0 .. nTreeProfs - 1]

                      -- Section 2: contour from Bates profiles (proper splines)
                      contourLines = if nTreeProfs >= 2
                        then ["i,j,theta_i,theta_j"]
                             ++ [ show i <> "," <> show j <> "," <> show ti <> "," <> show tj
                                | (i,j) <- [(i,j) | i <- [0..nTreeProfs-1], j <- [i+1..nTreeProfs-1]]
                                , (ti, tj) <- approximateContour kTree nSamples batesTreeProfiles i j 0.05
                                ]
                        else []

                      result = unlines $
                        ["param,tau," <> intercalate "," [ "theta_" <> show c | c <- [0..nTreeProfs-1] ] <> ",opt"]
                        ++ gridProfileLines
                        ++ [""]
                        ++ contourLines

                  mResult <- liftIO $ Control.Exception.try (evaluate (force result) :: IO String)
                  case mResult of
                    Left (ex :: SomeException) -> pure . SimpleStr $ "profiling failed: " ++ show ex
                    Right r -> pure . SimpleStr $ r

-- | Prediction-interval data for an e-class. Kept separate from
-- 'DBProfileData' so plotting the parameter profiles never triggers the
-- prediction computation (which is expensive and can fail for some models).
-- x0 is varied over its observed range; other variables are held at their
-- training mean. Output: ``method,<profile|laplace>`` then
-- ``x0,yhat,lower,upper`` rows.
run (DBPredictionData fname fitPath ds eid dataPath loss) = do
  mTree <- liftIO $ withBackend fname $ \db -> extractBestFromDB db eid
  case mTree of
    Nothing -> pure . SimpleStr $ "extraction failed for e-class " <> show eid
    Just tree0 -> do
      thetaText <- liftIO $ withBackend fitPath $ \fitDb -> do
        dsid <- Q.getOrCreateDatasetFit fitDb ds
        rows <- queryDb fitDb
          "SELECT theta FROM dataset_fit WHERE dataset_id = ? AND eid = ?"
          [SqlInteger (fromIntegral dsid), SqlInteger (fromIntegral eid)]
        case rows of
          [[th]] -> pure (sqlToText th)
          _      -> pure ""

      let theta0 = case parseTheta (T.unpack thetaText) of
            []    -> VU.empty
            (v:_) -> v
          dist = ciDistOf loss
          (tree, theta) = prepTreeTheta tree0 dist theta0

      if maxParamOf tree < 0
        then pure . SimpleStr $ "expression has no parameters, cannot compute prediction intervals"
        else do
          ((xTr, yTr, _, _), (mYErr, _), _, _) <- liftIO $ loadDataset dataPath True
          let et = compileTree dist xTr yTr mYErr tree
          mOptTheta <- liftIO $ Control.Exception.try $ mleWithRestarts et theta 10
          case mOptTheta of
            Left (ex :: SomeException) -> pure . SimpleStr $ "MLE optimization failed: " ++ show ex
            Right mleTheta -> do
              let stdErrsMle = _stdErr $ getStatsFromModel dist mYErr xTr yTr tree mleTheta
              mBatesProfiles <- liftIO $ Control.Exception.try $
                getAllProfiles Bates et mleTheta stdErrsMle [] 0.05
              case mBatesProfiles of
                Left (ex :: SomeException) -> pure . SimpleStr $ "Bates profiling failed: " ++ show ex
                Right batesProfiles -> do
                  let kTree = maxParamOf tree + 1
                      batesTreeProfiles = Prelude.take kTree batesProfiles
                      statsMle  = getStatsFromModel dist mYErr xTr yTr tree mleTheta
                      -- residual std for a true prediction interval
                      yhatTr    = compile xTr tree mleTheta
                      nTr       = VU.length yTr
                      kTh       = VU.length mleTheta
                      sigma     = sqrt (VU.sum (VU.zipWith (\a b -> (a-b)^2) yTr yhatTr)
                                          / fromIntegral (max 1 (nTr - kTh)))
                      (profRes, laplaceRes)
                        | null xTr = ((False, []), (False, []))
                        | otherwise =
                            let x0col = head xTr
                                xlo = VU.minimum x0col
                                xhi = VU.maximum x0col
                                nP  = 40   -- profile mode is expensive per point
                                xgrid = VU.generate nP
                                          (\i -> xlo + fromIntegral i / fromIntegral (nP-1) * (xhi-xlo))
                                colMean c
                                  | VU.null c = 0
                                  | otherwise = VU.sum c / fromIntegral (VU.length c)
                                xss = [ if i == 0 then xgrid
                                        else VU.replicate nP (colMean c)
                                      | (i, c) <- zip [0 :: Int ..] xTr ]
                            in ( predictionCSV dist mYErr xTr yTr tree mleTheta
                                               statsMle batesTreeProfiles sigma xss True
                               , predictionCSV dist mYErr xTr yTr tree mleTheta
                                               statsMle batesTreeProfiles sigma xss False )
                  -- Try the profile-likelihood band; fall back to the Laplace
                  -- approximation when the profile walk cannot be built (e.g.
                  -- calcTheta0 cannot invert a model where Param 0 appears in
                  -- both operands).
                  mProf <- liftIO $ Control.Exception.try (evaluate (force (snd profRes)))
                  let (usedProf, rows) = case mProf of
                        Right r -> (fst profRes, r)
                        Left (_ :: SomeException) -> (False, snd laplaceRes)
                      result = unlines $
                        ("method," <> (if usedProf then "profile" else "laplace"))
                        : ("x0,yhat,lower,upper" : rows)
                  mResult <- liftIO $ Control.Exception.try (evaluate (force result) :: IO String)
                  case mResult of
                    Left (ex :: SomeException) -> pure . SimpleStr $ "prediction failed: " ++ show ex
                    Right r -> pure . SimpleStr $ r

-- | DB-native optimize: extract the best expression, re-fit with NLopt,
-- write fitness back to dataset_fit. No in-memory graph needed for extraction;
-- fitting uses the dataset loaded inside this command.
run (DBOptimize fname fitPath ds dataPath eid ci lossName) = do
  let loss = fromMaybe (NLL Gaussian) (readLoss lossName)
  mTree <- liftIO $ withBackend fname $ \db -> extractBestFromDB db eid
  case mTree of
    Nothing -> pure $ SimpleStr "e-class not found or extraction failed"
    Just tree -> do
      -- Load the dataset data from its FILE PATH (dataPath) for fitting; the
      -- dataset identity (ds) is its name, used for the dataset_fit lookup.
      dataTrainsWP' <- liftIO $ Prelude.mapM (flip loadDataset True) (words dataPath)
      let dataTrains = Prelude.map (\((a, b, _, _), (c, _), v, _) -> ((a,b,c), v)) dataTrainsWP'
          trainDatas = Prelude.map fst dataTrains
          t = relabelParams tree
      -- Fit with NLopt using the monadic fitnessFunRep
      let dataTrainsVals = Prelude.zip trainDatas (Prelude.map snd dataTrains)
      response <- forM dataTrainsVals $ \(dt, dv) -> fitnessFunRep 100 loss dt t
      let fitness = Prelude.minimum (Prelude.map fst response)
          thetas = Prelude.map snd response
          thetaText = T.pack (serializeTheta thetas)
      -- Write to dataset_fit
      liftIO $ withBackend fitPath $ \fitDb -> do
        dsid <- Q.getOrCreateDatasetFit fitDb ds
        Q.writeDatasetFit fitDb dsid eid (Just fitness) Nothing thetaText 0
      pure $ SimpleStr ("optimized e-class " <> show eid <> ": fitness=" <> show fitness)

-- | DB-native subtrees: walk the best expression tree from DB pages and
-- collect all reachable e-class IDs. No in-memory graph needed.
run (DBSubtrees fname fitPath ds eid) = do
  eids <- liftIO $ withBackend fname $ \db -> expandTreeFromDB db eid
  pure . SimpleStr $ intercalate "," (map show eids)

-- | DB-native getNExprs: extract up to N expression variants from a single
-- e-class by reading its page and iterating over e-nodes.
run (DBGetNExprs fname fitPath ds n eid opts) =
  case parseDisplayArgs (words opts) of
    Left err -> pure . SimpleStr $ "getNExprs failed: " <> err
    Right (perm, asDiv, asSqr, mlen) -> do
      ts <- liftIO $ withBackend fname $ \db -> extractNFromDB db n mlen 15 eid
      let exprs = nubByKey showExpr ts
          -- permutations can change the printed size (a division moved to
          -- the head of a product adds its `1` placeholder), so the variants
          -- are re-checked against maxlen
          rows = nubByKey id [showExprOpts asDiv asSqr t
                             | t <- permuteSumMul perm exprs
                             , mlen <= 0 || exprSize t <= mlen]
      pure . SimpleStr $ intercalate "\n" ("Expression" : rows)

-- | DB-native getNEclasses: like getNExprs but returns e-class ID sets.
run (DBGetNEclasses fname fitPath ds n eid) = do
  eclassSets <- liftIO $ withBackend fname $ \db -> do
    mPage <- readPage db eid
    case mPage of
      Nothing -> pure []
      Just page -> do
        let ec = decode page :: EClass
            nodes = Prelude.take n $ Set.toList (_eNodes ec)
        forM nodes $ \en -> do
          let ids = collectEClassIds en
          pure ids
  let rows = [intercalate "," (map show ids) | ids <- eclassSets]
  pure . SimpleStr $ intercalate "\n" ("EClassIds" : rows)

-- | Resolve an e-class id to its canonical representative. Useful after
-- equality saturation has merged classes.
run (DBCanonicalEid fname _fitPath _ds eid) = do
  r <- liftIO $ withBackend fname $ \db -> do
         rows <- queryDb db "SELECT canonical FROM eclass WHERE eid = ?"
                           [SqlInteger (fromIntegral eid)]
         pure $ case rows of
           [[c]] -> Just (sqlToInt c)
           _     -> Nothing
  pure . SimpleStr $ case r of
    Nothing    -> "e-class " <> show eid <> " not found"
    Just canon -> show canon

-- | Enumerate canonical e-classes and their best expression:
-- @Id,Expression,Size,Key@. A non-positive limit means all canonical classes.
-- `Key` is a commutative/associative canonical key (see 'canonicalKey'), so
-- it can be joined across independently built e-graphs.
run (DBCanonicalExprs fname _fitPath _ds limit) = do
  entries <- liftIO $ withBackend fname $ \db -> do
    rows <- queryDb db
      "SELECT eid FROM eclass WHERE canonical = eid ORDER BY eid" []
    let eids = [ sqlToInt e | [e] <- rows ]
        selected = if limit > 0 then Prelude.take limit eids else eids
    forM selected $ \eid -> do
      mTree <- extractBestFromDB db eid
      pure $ case mTree of
        Nothing -> Nothing
        Just tree ->
          let t = relabelParams tree
          in Just (eid, showExpr t, countNodes t, canonicalKey t)
  let header = "Id,Expression,Size,Key"
      body = [ show eid <> "," <> expr <> "," <> show sz <> "," <> key
             | Just (eid, expr, sz, key) <- entries ]
  pure . SimpleStr $ intercalate "\n" (header : body)

-- | Enumerate fitted e-classes with their best expression and fitness:
-- @Id,Expression,Fitness,Key@. The key is canonical across databases.
run (DBFittedExprs fname fitPath ds limit) = do
  fits <- liftIO $ withBackend fitPath $ \fitDb -> do
    mds <- Q.datasetId fitDb ds
    case mds of
      Nothing   -> pure []
      Just dsid -> do
        rows <- queryDb fitDb
          "SELECT eid, fitness FROM dataset_fit \
          \WHERE dataset_id = ? AND fitness IS NOT NULL ORDER BY eid"
          [SqlInteger (fromIntegral dsid)]
        pure [ (sqlToInt e, f)
             | [e, fv] <- rows
             , Just f <- [sqlToMaybeDouble fv] ]
  entries <- liftIO $ withBackend fname $ \db ->
    forM (if limit > 0 then Prelude.take limit fits else fits) $ \(eid, fit) -> do
      mTree <- extractBestFromDB db eid
      pure $ case mTree of
        Nothing -> Nothing
        Just tree ->
          let t = relabelParams tree
          in Just (eid, showExpr t, fit, canonicalKey t)
  let header = "Id,Expression,Fitness,Key"
      body = [ show eid <> "," <> expr <> "," <> show fit <> "," <> key
             | Just (eid, expr, fit, key) <- entries ]
  pure . SimpleStr $ intercalate "\n" (header : body)

-- | DB-native eclass-terminals: walk all e-nodes in a class and collect
-- unique terminals (Var, Param, Const) with cycle detection.
run (DBEClassTerminals fname fitPath ds eid) = do
  terminals <- liftIO $ withBackend fname $ \db -> do
    mPage <- readPage db eid
    case mPage of
      Nothing -> pure []
      Just page -> do
        let ec = decode page :: EClass
            nodes = Set.toList (_eNodes ec)
        collectAllTerminals db eid nodes
  let rows = map (\(typ, name) -> typ <> "," <> name) terminals
  pure . SimpleStr $ intercalate "\n" ("Type,Name" : rows)

-- | DB-native e-node info: list every e-node in a class as (symbol, arity, cost).
run (DBENodeInfo fname fitPath ds eid) = do
  minfo <- liftIO $ withBackend fname $ \db -> do
    eid' <- canonicalEidDB db eid
    mPage <- readPage db eid'
    case mPage of
      Nothing -> pure Nothing
      Just page -> do
        let ec = decode page :: EClass
            nodes = Set.toList (_eNodes ec)
        infos <- foldM (\(acc, memo) en -> do
                          (c, memo') <- enodeCost db IntSet.empty memo 0 en
                          pure ((enodeSymbol en, enodeArity en, c) : acc, memo'))
                       ([], IntMap.empty) nodes
        pure . Just . reverse $ fst infos
  case minfo of
    Nothing -> pure . SimpleStr $ "e-class " <> show eid <> " not found"
    Just infos -> do
      let rows = [ sym <> "," <> show ar <> "," <> show c | (sym, ar, c) <- infos ]
      pure . SimpleStr $ intercalate "\n" ("Symbol,Arity,Cost" : rows)

-- | DB-native top with pattern matching: memory-bounded approach.
-- 1. Query top M candidates by fitness from dataset_fit (M >> N)
-- 2. For each candidate, load its best-expression tree and check pattern match
-- 3. Return the first N that match, with wildcard bindings
-- Memory is O(M + depth) — no full match result set in memory.
run (DBTopPattern fname fitPath ds n patStr isRoot negate ci loss) = do
  -- 1. Parse pattern
  let etree = parsePat (B.pack patStr)
  case etree of
    Left _ -> pure . SimpleStr $ "no parse for " <> patStr
    Right pat -> do
      let wildcards = collectWildcards pat
      -- 2. Get top M candidates by fitness (M = 10x requested N, bounded)
      let multiplier = 10
          m = n * multiplier
      candidates <- liftIO $ withBackend fitPath $ \fitDb -> do
        dsid <- Q.getOrCreateDatasetFit fitDb ds
        Q.topN fitDb dsid m
      -- 3. Check each candidate: extract its best tree and match against pattern
      matches <- liftIO $ withBackend fname $ \egDb ->
        fmap catMaybes $ forM candidates $ \(eid, fit) -> do
          mTree <- extractBestFromDB egDb eid
          case mTree of
            Nothing -> pure Nothing
            Just tree -> do
              let treePat = cata (\t -> Fixed t) tree
                  matched = if isRoot
                    then patternMatches pat treePat
                    else patternMatchesAny pat treePat
                  keep = if negate then not matched else matched
              if keep
                then case matchTree pat tree of
                       Just bindings -> pure $ Just (eid, fit, bindings)
                       Nothing       -> pure $ Just (eid, fit, Map.empty)
                else pure Nothing
      -- 4. Extract expressions for the final results
      rows <- liftIO $ withBackend fname $ \egDb ->
        forM (Prelude.take n matches) $ \(eid, fit, bindings) -> do
          mTree <- extractBestFromDB egDb eid
          pure (eid, fit, mTree, bindings)
      -- 5. For CI, read theta from fit DB and load dataset
      (thetaMap, mDataLoaded) <- case ci of
        Nothing -> pure ([], Nothing)
        Just dataPath -> do
          tm <- liftIO $ withBackend fitPath $ \fitDb -> do
            dsid <- Q.getOrCreateDatasetFit fitDb ds
            let eids = map (\(eid,_,_,_) -> eid) rows
                inClause = "(" <> T.pack (intercalate "," (map show eids)) <> ")"
            thRows <- queryDb fitDb
              ("SELECT eid, theta FROM dataset_fit WHERE dataset_id = ? AND eid IN " <> inClause)
              [SqlInteger (fromIntegral dsid)]
            pure [ (sqlToInt e, sqlToText t) | [e, t] <- thRows ]
          md <- liftIO $ do
            ((xTr, yTr, _, _), (mYErr, _), _, _) <- loadDataset dataPath True
            pure $ Just (xTr, yTr, mYErr)
          pure (tm, md)
      -- 6. Format output (with optional CI columns)
      body <- forM rows $ \(eid, fit, mTree, bindings) ->
        case mTree of
          Nothing -> pure (show eid <> ",<extraction failed>," <> show fit
                             <> concat (Prelude.replicate (length wildcards) ",?"), 0, [])
          Just tree -> do
            let t = showExpr tree
                wcCols = concatMap (\(c, vname) ->
                           case Map.lookup c bindings of
                             Just subtree -> "," <> showExpr subtree
                             Nothing      -> ",?")
                         wildcards
                base = intercalate "," [show eid, t, show fit] <> wcCols
            case (ci, mDataLoaded) of
              (Just _, Just (xTr, yTr, mYErr)) -> do
                let thetaText = lookup eid thetaMap
                    theta = case thetaText of
                      Nothing -> VU.empty
                      Just th -> case parseTheta (T.unpack th) of
                        []    -> VU.empty
                        (v:_) -> v
                ciPairs <- liftIO $ profileCIsFor loss mYErr xTr yTr tree theta
                pure $ case ciPairs of
                  Left _   -> (base, 0, [])
                  Right ps -> (base, length ps, ps)
              _ -> pure (base, 0, [])
      let maxP  = maximum (0 : [nP | (_, nP, _) <- body])
          ciHdr = concat [ ",ci_param_lower_" <> show i <> ",ci_param_upper_" <> show i
                         | i <- [0 .. maxP - 1] ]
          wcHdr = concat ["," <> vname | (_, vname) <- wildcards]
          header = "Id,Expression,Fitness" <> wcHdr <> maybe "" (const ciHdr) ci
          body' = [ base <> maybe "" (const (if maxP > 0 then "," <> intercalate "," (ciCells maxP ps) else "")) ci
                  | (base, _, ps) <- body ]
      pure . SimpleStr $ intercalate "\n" (header : body')

-- | Out-of-core seed import: stream every expression from the CSV file
-- directly into the database (structural, content-addressed) instead of first
-- building the e-graph in RAM. The produced DB is identical to 'persist' of
-- the corresponding in-memory seed and can be saturated with 'dbEqSat'.
run (ImportDB fname fitPath eqs ds dist varnames params) = do
  let alg = getFormat eqs
      toT  [eq, t, f] = (eq, Prelude.map Prelude.read $ Prelude.filter (not.null) $ splitOn ";" t, fromMaybe (-1.0/0.0) $ readMaybe f)
      toT xss = error $ show xss
      parseOne (eq, ps, f) = case parseSR alg (B.pack varnames) False (B.pack eq) of
        Left _ -> Nothing
        Right tree' -> do
          let (tree, pvs) = if params then floatConstsToParam tree' else (tree', [])
              theta       = if params then if dist==MSE then pvs <> ps else pvs else ps
          Just (relabelP0 tree, [VU.fromList theta], Just f)
  content <- liftIO $ Prelude.map (toT . splitOn ",") . lines <$> readFile eqs
  r <- liftIO $ withBackend fname $ \db -> importEqs db (Just ds) (catMaybes (Prelude.map parseOne content))
  -- In split-DB mode the fit data (dataset_fit, expression_index) written by
  -- importEqs lands in the egraph DB; copy those rows to the fit DB so report/
  -- top/optimize (which read the fit DB) see the imported fitness.
  liftIO $ when (fitPath /= fname && not (null fitPath)) $
    withBackend fname $ \egDb ->
      withBackend fitPath $ \fitDb -> do
        createSchemaFit fitDb
        dsid <- Q.getOrCreateDatasetFit fitDb ds
        copyFitRows egDb dsid fitDb dsid
  pure . SimpleStr $ case r of
    Left err -> "db-import failed: " <> err
    Right s  -> "imported " <> show (isExpressions s) <> " expressions (" <> show (isClasses s) <> " e-classes) into " <> fname
  where
    relabelP0 = cata alg
      where
        alg (Uni f t) = Fix (Uni f t)
        alg (Bin op l r) = Fix (Bin op l r)
        alg (Param ix) = Fix (Param 0)
        alg x = Fix x

run (DistTokens n) = do
  ee <- if n > 0
           then IntSet.toList . IntSet.fromList <$> getTopFitEClassThat n (const True)
           else getAllEvaluatedEClasses
  allPats <- getAllTokensFrom Map.empty ee
  pure . Counts $ (Map.toList allPats)

run (ExtractPat eid) = do
  pats <- getAllPatterns (<= 10) eid
  pure . Counts $ Prelude.map (\(p, c) -> (p, (c, 0))) $ Map.toList pats

run (PatternMap patStr mLimit) = do
  let etree = parsePat $ B.pack patStr
  case etree of
    Left _ -> pure . SimpleStr $ "no parse for " <> patStr
    Right pat -> do
      let wildcards = collectWildcards pat
          wcEnum = Map.fromList [(fromEnum c, vname) | (c, vname) <- wildcards]
      results <- match pat
      rows <- forM results $ \(_subst, root) ->
        case root of
          Left eid -> do
            eid' <- canonical eid
            best <- relabelParams <$> getBestExpr eid'
            let rootExpr = showExpr best
            wcCols <- forM wildcards $ \(c, vname) -> do
              let varKey = Right (fromEnum c)
              case Map.lookup varKey _subst of
                Just (SVOne (Left weid)) -> do
                  weid' <- canonical weid
                  wbest <- relabelParams <$> getBestExpr weid'
                  pure (vname, showExpr wbest, show weid')
                _ -> pure (vname, "?", "?")
            pure (rootExpr, wcCols)
          _ -> pure ("?", [])
      let limited = maybe id Prelude.take mLimit rows
          header = "Match,Expression" <> concat ["," <> vname <> "," <> vname <> "_eid" | (_, vname) <- wildcards]
          body = [ intercalate "," (show idx : expr : concatMap (\(_, e, eid') -> [e, eid']) wc)
                 | (idx, (expr, wc)) <- zip [0 :: Int ..] limited]
      pure . SimpleStr $ intercalate "\n" (header : body)

run (EClassTerminals eid) = do
  ec <- getEClass eid
  let nodes = Set.toList (_eNodes ec)
  terms <- evalStateT (concat <$> mapM collectFromNode nodes) Set.empty
  let header = "Type,Name"
      rows = [ intercalate "," [kind, name] | (kind, name) <- sortOn snd terms ]
  pure . SimpleStr $ if null rows then header else intercalate "\n" (header : rows)
  where
    collectFromNode :: ENode -> StateT (Set.HashSet Int) MyEGraph [(String, String)]
    collectFromNode (EVar ix)   = pure [("Var", 'x' : show ix)]
    collectFromNode (EParam ix) = pure [("Param", 't' : show ix)]
    collectFromNode (EConst x)  = pure [("Const", show x)]
    collectFromNode en = do
      let children = eChildren en
      concat <$> mapM collectFromEc children

    collectFromEc :: EClassId -> StateT (Set.HashSet Int) MyEGraph [(String, String)]
    collectFromEc ecId = do
      ecId' <- lift $ canonical ecId
      visited <- get
      if ecId' `Set.member` visited
        then pure []
        else do
          modify' (Set.insert ecId')
          ec <- lift $ getEClass ecId'
          let nodes = Set.toList (_eNodes ec)
          concat <$> mapM collectFromNode nodes

--run (EqSatStep n dataInfo) = do (forM rewrites $ \r -> runEqSat myCost [r] n) >> refitChanged dataInfo
--                                pure NoPrint
run (EqSatStep n rs dataInfo) = do
  erules <- liftIO $ resolveRules rs
  case erules of
    Left err -> pure . SimpleStr $ "eqsat failed: " <> err
    Right rules -> do createDB
                      forM_ [1..n] $ \_ -> (do runEqSat myCost rules 1
                                               createDB
                                               -- durable commit point: write back any
                                               -- dirty e-class pages (no-op unless paged)
                                               flushGraphStore)
                      refitChanged dataInfo
                      pure NoPrint

run (GetNExprs n eid opts) =
  case parseDisplayArgs (words opts) of
    Left err -> pure . SimpleStr $ "getNExprs failed: " <> err
    Right (perm, asDiv, asSqr, mlen)
      | asDiv || asSqr -> pure . SimpleStr $
          "getNExprs failed: the div and sqr display options are only supported by the DB-native getNExprs"
      | otherwise -> do ts <- getNExpressionsFrom n mlen eid
                        pure $ MultiTrees [ t | t <- permuteSumMul perm ts
                                             , mlen <= 0 || exprSize t <= mlen ]

run (GetNEclass n eid) = do
  ids <- getNEclassFrom n eid
  pure $ MultiClass ids

-- dataInfo = (dist, trainDatas, testData)
--  runEqSat myCost rewrites 1

-- * DB-native bounded-N commands (top-N with hard cap of 10000)

-- | DB-native distribution: pattern enumeration over top-N expressions.
run (DBDistribution fname fitPath ds n) = do
  let n' = clampN n
  candidates <- liftIO $ withBackend fitPath $ \fitDb -> do
    dsid <- Q.getOrCreateDatasetFit fitDb ds
    Q.topN fitDb dsid n'
  results <- liftIO $ withBackend fname $ \egDb ->
    fmap (Map.unionsWith addTuple) $ forM candidates $ \(eid, fit) -> do
      mTree <- extractBestFromDB egDb eid
      case mTree of
        Nothing -> pure Map.empty
        Just tree -> pure $ Map.map (, fit) (getAllPatternsOnTree (relabelParams tree))
  let averaged = Map.map (\(v1, v2) -> (v1, v2 / fromIntegral v1)) results
      sorted = sortOn (Down . snd . snd) (Map.toList averaged)
      header = "Pattern,Count,AvgFitness"
      body = [ patternToString p <> "," <> show cnt <> "," <> show avgFit
             | (p, (cnt, avgFit)) <- sorted ]
  pure . SimpleStr $ intercalate "\n" (header : body)

-- | DB-native modularity: find reusable sub-components in top-N expressions.
run (DBModularity fname fitPath ds n) = do
  let n' = clampN n
  candidates <- liftIO $ withBackend fitPath $ \fitDb -> do
    dsid <- Q.getOrCreateDatasetFit fitDb ds
    Q.topN fitDb dsid n'
  freqMap <- liftIO $ withBackend fname $ \egDb ->
    foldM (\acc (eid, _) -> do
      eids <- expandTreeFromDB egDb eid
      pure $ foldl' (\m e -> Map.insertWith (+) e (1 :: Int) m) acc eids
    ) Map.empty candidates
  let reusable = Map.filter (> 1) freqMap
      sorted = sortOn (Down . snd) (Map.toList reusable)
      header = "SubEClassId,RefCount"
      body = [ show eid <> "," <> show cnt | (eid, cnt) <- sorted ]
  pure . SimpleStr $ intercalate "\n" (header : body)

-- | DB-native count-pattern: count structural pattern matches in top-N expressions.
run (DBCountPat fname fitPath ds patStr n) = do
  let n' = clampN n
  case parsePat (B.pack patStr) of
    Left _ -> pure . SimpleStr $ "no parse for " <> patStr
    Right pat -> do
      candidates <- liftIO $ withBackend fitPath $ \fitDb -> do
        dsid <- Q.getOrCreateDatasetFit fitDb ds
        Q.topN fitDb dsid n'
      count <- liftIO $ withBackend fname $ \egDb ->
        foldM (\acc (eid, _) -> do
          mTree <- extractBestFromDB egDb eid
          case mTree of
            Nothing -> pure acc
            Just tree -> do
              let treePat = cata (\t -> Fixed t) tree
                  matched = patternMatches pat treePat || patternMatchesAny pat treePat
              pure (if matched then acc + 1 else acc)
        ) 0 candidates
      pure . SimpleStr $ "pattern '" <> patStr <> "' matched " <> show count <> " of " <> show n' <> " expressions"

-- | DB-native pattern-map: show wildcard bindings for pattern matches in top-N.
run (DBPatternMap fname fitPath ds patStr n) = do
  let n' = clampN n
  case parsePat (B.pack patStr) of
    Left _ -> pure . SimpleStr $ "no parse for " <> patStr
    Right pat -> do
      let wildcards = collectWildcards pat
      candidates <- liftIO $ withBackend fitPath $ \fitDb -> do
        dsid <- Q.getOrCreateDatasetFit fitDb ds
        Q.topN fitDb dsid n'
      matches <- liftIO $ withBackend fname $ \egDb ->
        fmap catMaybes $ forM candidates $ \(eid, fit) -> do
          mTree <- extractBestFromDB egDb eid
          case mTree of
            Nothing -> pure Nothing
            Just tree -> do
              let treePat = cata (\t -> Fixed t) tree
                  matched = patternMatches pat treePat || patternMatchesAny pat treePat
              if matched
                then case matchTree pat tree of
                       Just bindings -> pure $ Just (eid, fit, tree, bindings)
                       Nothing       -> pure Nothing
                else pure Nothing
      let header = "Id,Expression,Fitness" <> concat ["," <> vname | (_, vname) <- wildcards]
          body = [ intercalate "," [show eid, showExpr tree, show fit]
                    <> concatMap (\(c, vname) ->
                         case Map.lookup c bindings of
                           Just subtree -> "," <> showExpr subtree
                           Nothing      -> ",?")
                   wildcards
                 | (eid, fit, tree, bindings) <- matches ]
      pure . SimpleStr $ intercalate "\n" (header : body)

-- | DB-native extract-pattern: enumerate patterns in a single expression.
run (DBExtractPat fname fitPath ds eid) = do
  mTree <- liftIO $ withBackend fname $ \db -> extractBestFromDB db eid
  case mTree of
    Nothing -> pure . SimpleStr $ "e-class " <> show eid <> " not found or extraction failed"
    Just tree0 -> do
      let tree = relabelParams tree0
          pats = getAllPatternsOnTree tree
          sorted = sortOn (Down . snd) (Map.toList pats)
          header = "Pattern,Count"
          body = [ patternToString p <> "," <> show c | (p, c) <- sorted ]
      pure . SimpleStr $ intercalate "\n" (header : body)

-- | DB-native pattern-instances: enumerate patterns for many roots.
-- Emits one row per (root e-class, pattern) occurrence. Roots come from a
-- roots file (one e-id per line, "-" = none), or the top-N e-classes of a
-- dataset, or every canonical e-class when n = 0.
run (DBPatternInstances fname fitPath ds n minSize maxSize rootsFile) = do
  roots <- liftIO $
    if not (null rootsFile) && rootsFile /= "-"
      then do
        content <- readFile rootsFile
        pure $ catMaybes
          [ readMaybe (T.unpack (T.strip (T.pack l))) :: Maybe Int
          | l <- lines content ]
      else if n > 0
        then withBackend fitPath $ \fitDb -> do
               dsid <- Q.getOrCreateDatasetFit fitDb ds
               map fst <$> Q.topN fitDb dsid (clampN n)
        else withBackend fname $ \db -> do
               rows <- queryDb db
                 "SELECT eid FROM eclass WHERE canonical = eid ORDER BY eid" []
               pure [ sqlToInt r | [r] <- rows ]
  let minSz = max 1 minSize
      maxSz = maxSize
  rows <- liftIO $ withBackend fname $ \egDb ->
    fmap concat $ forM roots $ \eid -> do
      mTree <- extractBestFromDB egDb eid
      case mTree of
        Nothing -> pure []
        Just tree0 -> do
          let tree = relabelParams tree0
              expr = showExpr tree
              sz   = countNodes tree
              pats = Map.toList (getAllPatternsOnTreeBounded maxSz tree)
          pure
            [ [show eid, quoteCSV expr, show sz, patternToString pat,
               show (lenPat pat), show cnt]
            | (pat, cnt) <- pats
            , lenPat pat >= minSz
            , maxSz <= 0 || lenPat pat <= maxSz
            , pat /= VarPat 'A'
            ]
  let header = "RootId,RootExpression,RootSize,Pattern,PatternSize,PatternCount"
      body = map (intercalate ",") rows
  pure . SimpleStr $ intercalate "\n" (header : body)
  where
    quoteCSV x = "\"" <> concatMap esc x <> "\""
    esc '"' = "\"\""
    esc c   = [c]

-- | DB-native distributionOfTokens: count token frequencies in top-N expressions.
run (DBDistTokens fname fitPath ds n) = do
  let n' = clampN n
  candidates <- liftIO $ withBackend fitPath $ \fitDb -> do
    dsid <- Q.getOrCreateDatasetFit fitDb ds
    Q.topN fitDb dsid n'
  results <- liftIO $ withBackend fname $ \egDb ->
    fmap (Map.unionsWith addTuple) $ forM candidates $ \(eid, fit) -> do
      mTree <- extractBestFromDB egDb eid
      case mTree of
        Nothing -> pure Map.empty
        Just tree -> pure $ Map.map (, fit) (getAllTokensOnTree tree)
  let averaged = Map.map (\(v1, v2) -> (v1, v2 / fromIntegral v1)) results
      sorted = sortOn (Down . snd . snd) (Map.toList averaged)
      header = "Token,Count,AvgFitness"
      body = [ show t <> "," <> show cnt <> "," <> show avgFit
             | (t, (cnt, avgFit)) <- sorted ]
  pure . SimpleStr $ intercalate "\n" (header : body)

-- | Local eggp delta: insert a single expression into the DB-backed (paged)
-- graph. Its subgraph is written through (content-addressed: existing
-- subexpressions dedup against the live tables) and every genuinely-new class is
-- marked as part of the re-saturation frontier, so a later 'dbEqSatFrontier'
-- re-saturates only what changed. The root e-class id is returned (symmetric
-- with the in-memory 'insert') so the eggp loop can track / evaluate it, and the
-- expression is recorded in @expression_index@ (item: "was this seen?").
-- O(subgraph) work, O(1) memory.
--
-- Also reports whether the root e-class already existed before this call
-- (i.e. the expression was structurally present in the graph). It does not
-- fit/evaluate anything.
dbInsertImpl :: String -> String -> String -> String -> String
             -> MyEGraph (Either String (EClassId, Bool))
dbInsertImpl fname fitPath ds alg expr = do
  let (algs, relabel) = parseInsertAlg alg
      etree = parseSRWith relabel algs "" False (B.pack expr)
      fp = effectiveFitPath fname fitPath
      split = isSplitPath fname fitPath
  liftIO $ case etree of
    Left _     -> pure (Left "no parse")
    Right tree -> do
      dsid <- withBackend fp $ \fitDb -> Q.getOrCreateDatasetFit fitDb ds
      withBackend fname $ \db -> do
        -- Ensure the egraph tables exist on the egraph DB. With a separate fit
        -- DB this is required before the first insert, because node insertion
        -- dedupes against eclass_node. Split mode creates structure only.
        if split then createSchemaStructure db else createSchema db
        er <- if split
                then loadGraphLazyNoFit db 50000 100000 100000
                else loadGraphLazy db dsid 50000 100000 100000
        -- no e-graph stored yet: seed an empty paged graph so the first insert
        -- works (subsequent inserts load the now-existing graph).
        eg0 <- case er of
          Left _  -> emptyPagedGraph db 50000 100000 100000
          Right eg -> pure eg
        case _classStore eg0 of
          Nothing -> pure (Left "db-insert requires a paged graph")
          Just _  -> do
            -- E-class ids are allocated monotonically from '_nextId'. A root
            -- id below the pre-insert watermark already existed; a new root
            -- receives the current watermark (or higher).
            let nextBefore = _nextId (_eDB eg0)
            (eid, eg') <- runStateT (fromTree myCost tree) eg0
            let existed = eid < nextBefore
            flushStore eg'
            sr <- if split
                    then saveGraphStructure db eg'
                    else saveGraph db dsid eg'
            case sr of
              Left err -> pure (Left err)
              Right () -> do
                -- The egraph DB now has the eclass_node table
                -- recordExpressionIndex reads; the expression_index row itself
                -- goes to the fit DB (which may be a separate file).
                withBackend fp $ \fitDb -> recordExpressionIndex db fitDb dsid eid
                pure (Right (eid, existed))

-- | Helper: add tuples element-wise
addTuple :: (Int, Double) -> (Int, Double) -> (Int, Double)
addTuple (a, b) (c, d) = (a + c, b + d)

-- | Human-readable symbol for an e-node.
enodeSymbol :: ENode -> String
enodeSymbol (EVar ix)       = 'x' : show ix
enodeSymbol (EParam ix)     = 't' : show ix
enodeSymbol (EConst x)      = show x
enodeSymbol (EUni f _)      = show f
enodeSymbol (EBin op _ _)   = showOp op
enodeSymbol (ENAry op _)    = showOp (toOp op)

-- | Number of children of an e-node (operand occurrences for ENAry).
enodeArity :: ENode -> Int
enodeArity (EVar _)      = 0
enodeArity (EParam _)    = 0
enodeArity (EConst _)    = 0
enodeArity (EUni _ _)    = 1
enodeArity (EBin _ _ _)  = 2
enodeArity (ENAry _ m)   = sum (IntMap.elems m)

-- | Local cost of an e-node under the default cost function, with placeholder
-- children (the child costs are added by 'enodeCost').
enodeLocalCost :: ENode -> Int
enodeLocalCost (EVar ix)       = myCost (Var ix)
enodeLocalCost (EParam ix)     = myCost (Param ix)
enodeLocalCost (EConst x)      = myCost (Const x)
enodeLocalCost (EUni f _)      = myCost (Uni f 0)
enodeLocalCost (EBin op _ _)   = myCost (Bin op 0 0)
enodeLocalCost (ENAry op _)    = myCost (Bin (toOp op) 0 0)

-- | Total cost of an e-node: its local cost plus the best costs of its
-- children. Stored class costs are reused when available; otherwise the cost
-- is computed recursively from the class's best e-node.
enodeCost :: SqlBackend db => db -> IntSet.IntSet -> IntMap.IntMap Int -> Int -> ENode -> IO (Int, IntMap.IntMap Int)
enodeCost db seen memo depth en =
  case en of
    EVar _     -> pure (local, memo)
    EParam _   -> pure (local, memo)
    EConst _   -> pure (local, memo)
    EUni _ t   -> do
      (ct, memo') <- classCost db seen memo depth t
      pure (local + ct, memo')
    EBin _ l r -> do
      (cl, memo1) <- classCost db seen memo depth l
      (cr, memo2) <- classCost db seen memo1 depth r
      pure (local + cl + cr, memo2)
    ENAry _ m -> do
      (total, memo') <- foldM (\(acc, mm) (cid, cnt) -> do
                                 (c, mm') <- classCost db seen mm depth cid
                                 pure (acc + c * cnt, mm'))
                              (0, memo) (IntMap.toList m)
      pure (local + total, memo')
  where
    local = enodeLocalCost en

classCost :: SqlBackend db => db -> IntSet.IntSet -> IntMap.IntMap Int -> Int -> EClassId -> IO (Int, IntMap.IntMap Int)
classCost db seen memo depth eid
  | depth >= 200 = pure (0, memo)
  | IntSet.member eid seen = pure (0, memo)
  | Just c <- IntMap.lookup eid memo = pure (c, memo)
  | otherwise = do
      eid' <- canonicalEidDB db eid
      if eid' /= eid
        then do
          (c, memo') <- classCost db seen memo depth eid'
          pure (c, IntMap.insert eid c memo')
        else do
          mPage <- readPage db eid
          case mPage of
            Nothing -> pure (0, memo)
            Just page -> do
              let ec = decode page :: EClass
                  stored = _cost (_info ec)
              if stored > 0
                then pure (stored, IntMap.insert eid stored memo)
                else do
                  (c, memo') <- enodeCost db (IntSet.insert eid seen) memo (depth + 1) (_best (_info ec))
                  pure (c, IntMap.insert eid c memo')

-- | Resolve an e-class id to its canonical root (bounded chain walk).
canonicalEidDB :: SqlBackend db => db -> EClassId -> IO EClassId
canonicalEidDB db = go (0 :: Int)
  where
    go k eid
      | k >= 16 = pure eid
      | otherwise = do
          rows <- queryDb db "SELECT canonical FROM eclass WHERE eid = ?"
                    [SqlInteger (fromIntegral eid)]
          case rows of
            [[c]] | sqlToInt c /= eid -> go (k + 1) (sqlToInt c)
            _                         -> pure eid

-- | Canonical key for cross-database expression joins. Parameters are expected
-- to be relabelled first (see 'DBCanonicalExprs'), and Add/Mul operands are
-- flattened, sorted, and printed in a fixed order so independent e-graphs with
-- different e-class ids/operand orders produce the same key.
canonicalKey :: Fix SRTree -> String
canonicalKey t@(Fix (Bin Add _ _)) =
  "bAdd(" <> intercalate ";" (sort (map canonicalKey (flattenCommutative Add t))) <> ")"
canonicalKey t@(Fix (Bin Mul _ _)) =
  "bMul(" <> intercalate ";" (sort (map canonicalKey (flattenCommutative Mul t))) <> ")"
canonicalKey (Fix (Bin op l r)) =
  "b" <> show op <> "(" <> canonicalKey l <> ";" <> canonicalKey r <> ")"
canonicalKey (Fix (Uni f t)) = "u" <> show f <> "(" <> canonicalKey t <> ")"
canonicalKey (Fix (Var i))   = "x" <> show i
canonicalKey (Fix (Param i)) = "t" <> show i
canonicalKey (Fix (Const x)) = "c" <> show x
canonicalKey (Fix (Y i))     = "y" <> show i

flattenCommutative :: Op -> Fix SRTree -> [Fix SRTree]
flattenCommutative op (Fix (Bin op' l r))
  | op == op' = flattenCommutative op l ++ flattenCommutative op r
flattenCommutative _ t = [t]

-- | Max N cap for bounded DB-native commands
maxBoundedN :: Int
maxBoundedN = 10000

clampN :: Int -> Int
clampN n = Prelude.min n maxBoundedN

-- | Pure pattern enumeration on a Fix SRTree (no IO, no state).
-- Returns Map Pattern Int counting occurrences of each structural sub-pattern.
getAllPatternsOnTree :: Fix SRTree -> Map.Map Pattern Int
getAllPatternsOnTree tree = go Map.empty tree
  where
    go acc (Fix (Var ix))     = Map.insertWith (+) (Fixed (Var ix)) 1
                                $ Map.insertWith (+) (VarPat 'A') 1 acc
    go acc (Fix (Param ix))   = Map.insertWith (+) (Fixed (Param ix)) 1
                                $ Map.insertWith (+) (VarPat 'A') 1 acc
    go acc (Fix (Const x))    = Map.insertWith (+) (Fixed (Const x)) 1
                                $ Map.insertWith (+) (VarPat 'A') 1 acc
    go acc (Fix (Uni f t))    = let pats = go Map.empty t
                                    acc' = Map.insertWith (+) (VarPat 'A') 1 acc
                                in Map.unionWith (+) acc'
                                   (Map.mapKeys (\t' -> Fixed (Uni f t')) pats)
    go acc (Fix (Bin op l r)) = let patsL = go Map.empty l
                                    patsR = go Map.empty r
                                    acc'  = Map.insertWith (+) (VarPat 'A') 1 acc
                                in Map.unionWith (+) acc'
                                   (Map.fromList [(relabelVarPat (Fixed (Bin op l' r')), min vl vr)
                                                 | (l', vl) <- Map.toList patsL
                                                 , (r', vr) <- Map.toList patsR])
    go acc (Fix (Y _))        = Map.insertWith (+) (VarPat 'A') 1 acc

-- | Size-bounded pattern enumeration.  Patterns larger than @maxSize@ are
-- pruned during the recursive combination step instead of being materialised
-- and filtered afterwards.  This is essential for large/repetitive trees,
-- where the unbounded map can be combinatorially huge.
getAllPatternsOnTreeBounded :: Int -> Fix SRTree -> Map.Map Pattern Int
getAllPatternsOnTreeBounded maxSize
  | maxSize <= 0 = getAllPatternsOnTree
  | otherwise = go
  where
    keeps p = lenPat p <= maxSize

    go (Fix (Var ix))     = Map.fromList
                              [ (Fixed (Var ix), 1), (VarPat 'A', 1) ]
    go (Fix (Param ix))   = Map.fromList
                              [ (Fixed (Param ix), 1), (VarPat 'A', 1) ]
    go (Fix (Const x))    = Map.fromList
                              [ (Fixed (Const x), 1), (VarPat 'A', 1) ]
    go (Fix (Uni f t))    =
      let pats = go t
          acc  = Map.insertWith (+) (VarPat 'A') 1
                   (Map.mapKeys (\t' -> Fixed (Uni f t')) pats)
      in Map.filterWithKey (\k _ -> keeps k) acc
    go (Fix (Bin op l r)) =
      let patsL = go l
          patsR = go r
          combos = Map.fromList
            [ (p, min vl vr)
            | (l', vl) <- Map.toList patsL
            , (r', vr) <- Map.toList patsR
            , let p = relabelVarPat (Fixed (Bin op l' r'))
            , keeps p
            ]
          acc = Map.insertWith (+) (VarPat 'A') 1 combos
      in Map.filterWithKey (\k _ -> keeps k) acc
    go (Fix (Y _))        = Map.singleton (VarPat 'A') 1

-- | Pure token frequency counting on a Fix SRTree.
-- Counts operator shapes (e.g., "how many Add, how many Exp").
getAllTokensOnTree :: Fix SRTree -> Map.Map Pattern Int
getAllTokensOnTree tree = go Map.empty tree
  where
    go acc (Fix (Var ix))     = Map.insertWith (+) (Fixed (Var ix)) 1 acc
    go acc (Fix (Param ix))   = Map.insertWith (+) (Fixed (Param ix)) 1 acc
    go acc (Fix (Const x))    = Map.insertWith (+) (Fixed (Const x)) 1 acc
    go acc (Fix (Uni f t))    = Map.insertWith (+) (Fixed (Uni f (VarPat 'A'))) 1
                                $ go acc t
    go acc (Fix (Bin op l r)) = Map.insertWith (+) (Fixed (Bin op (VarPat 'A') (VarPat 'B'))) 1
                                $ go (go acc l) r
    go acc (Fix (Y _))        = acc

-- * DB-native helper functions (for commands that don't load in-memory EGraph)

-- | Collect all eclass IDs reachable from a root by walking @_best@ pointers
-- through DB pages. O(depth) memory, no in-memory EGraph needed.
expandTreeFromDB :: SqlBackend db => db -> EClassId -> IO [EClassId]
expandTreeFromDB db root = IntSet.toList <$> go IntSet.empty 0 root
  where
    go seen _ eid | IntSet.member eid seen = pure seen
    go seen n _ | n >= 200 = pure seen
    go seen n eid = do
      mPage <- readPage db eid
      case mPage of
        Nothing -> pure (IntSet.insert eid seen)
        Just page -> do
          let ec = decode page :: EClass
              seen' = IntSet.insert eid seen
              best = _best (_info ec)
          goNode seen' (n+1) best

    goNode seen _ (EVar _)   = pure seen
    goNode seen _ (EParam _) = pure seen
    goNode seen _ (EConst _) = pure seen
    goNode seen n (EUni _ t) = go seen n t
    goNode seen n (EBin _ l r) = do
      s <- go seen n l
      go s n r
    goNode seen n (ENAry _ m) =
      foldM (\s (cid, _) -> go s n cid) seen (IntMap.toAscList m)

-- Helper: extract a tree from a single ENode (for DBGetNExprs)
extractTreeFromNode :: SqlBackend db => db -> IntSet.IntSet -> Int -> ENode -> IO (Maybe (Fix SRTree))
extractTreeFromNode _ _ _ (EVar ix)   = pure (Just (Fix (Var ix)))
extractTreeFromNode _ _ _ (EParam ix) = pure (Just (Fix (Param ix)))
extractTreeFromNode _ _ _ (EConst x)  = pure (Just (Fix (Const x)))
extractTreeFromNode db seen n (EUni f t) = do
  mt <- extractTreeFromPage db seen (n+1) t
  pure $ Fix . Uni f <$> mt
extractTreeFromNode db seen n (EBin op l r) = do
  ml <- extractTreeFromPage db seen (n+1) l
  case ml of
    Nothing -> pure Nothing
    Just l' -> do
      mr <- extractTreeFromPage db seen (n+1) r
      pure $ Fix . Bin op l' <$> mr
extractTreeFromNode db seen n (ENAry op m) = do
  let children = IntMap.toAscList m
  mts <- expandNaryNodes db seen (n+1) children
  pure $ naryTreeOp op <$> mts

extractTreeFromPage :: SqlBackend db => db -> IntSet.IntSet -> Int -> EClassId -> IO (Maybe (Fix SRTree))
extractTreeFromPage _ _ n _ | n >= 200 = pure Nothing
extractTreeFromPage db seen n eid
  | IntSet.member eid seen = pure Nothing
  | otherwise = do
      mPage <- readPage db eid
      case mPage of
        Nothing -> pure Nothing
        Just page -> do
          let ec = decode page :: EClass
              nodes = Set.toList (_eNodes ec)
          case nodes of
            [] -> pure Nothing
            (en : _) -> extractTreeFromNode db (IntSet.insert eid seen) n en

expandNaryNodes :: SqlBackend db => db -> IntSet.IntSet -> Int -> [(EClassId, Int)] -> IO (Maybe [Fix SRTree])
expandNaryNodes _ _ _ [] = pure (Just [])
expandNaryNodes db seen n ((cid, cnt) : rest) = do
  mc <- extractTreeFromPage db seen n cid
  case mc of
    Nothing -> pure Nothing
    Just c -> do
      mrest <- expandNaryNodes db seen (n+1) rest
      case mrest of
        Nothing -> pure Nothing
        Just rs -> pure (Just (replicate (min cnt (200 - n)) c ++ rs))

naryTreeOp :: NOp -> [Fix SRTree] -> Fix SRTree
naryTreeOp _ [] = Fix (Var 0)
naryTreeOp op ts = foldr1 (\a b -> Fix (Bin (toOp op) a b)) (sortTrees ts)

-- | Enumerates up to @n@ expressions rooted at @eid@ by crossing the e-node
-- alternatives of every child e-class (the DB-native counterpart of
-- 'getNExpressionsFrom'), with a depth cap @d@ (15, as in the in-memory
-- version) and the same per-path e-class visit budget ('maxClassVisits'):
-- a class whose path budget is exhausted contributes no trees, cutting cyclic
-- re-entry (e.g. from a @v0 -> v0 * v0 / v0@ rewrite) instead of expanding it
-- to the depth cap. Trees of size more than @mlen@ (@mlen <= 0@ = no limit,
-- size as in 'exprSize': printed variables/parameters/operators, constants
-- not counted) are pruned as they are built, so long (e.g. cycle-spliced)
-- variants do not consume the row budget. A merged-away id (no page, or an
-- emptied one) is retried at its canonical root, so ids orphaned by
-- @merge@ (e.g. by a @t0 -> square(t0)@ rule) do not silently empty the
-- whole enumeration. The caller dedupes; 'naryTreeOp' rebuilds n-ary nodes.
extractNFromDB :: SqlBackend db => db -> Int -> Int -> Int -> EClassId -> IO [Fix SRTree]
extractNFromDB db n mlen d eid = do
  ref   <- newIORef maxExtractNodes
  cache <- (,) <$> newIORef IntMap.empty <*> newIORef IntMap.empty
  extractNFromDBVis db ref cache n mlen d maxExtractNodes IntMap.empty eid

-- | @bud@ is the caller's slice of the *global* expansion budget (@ref@):
-- every call decrements the global counter (bounding the total work) and
-- fans its own slice out equally among its e-nodes/children (bounding each
-- participant, so cycle e-nodes cannot starve the natural ones).
extractNFromDBVis :: SqlBackend db => db -> IORef Int -> (IORef (IntMap.IntMap (Maybe EClass)), IORef (IntMap.IntMap EClassId)) -> Int -> Int -> Int -> Int -> IntMap.IntMap Int -> EClassId -> IO [Fix SRTree]
extractNFromDBVis db ref cache n mlen d bud visits eid
  | bud <= 0 || d <= 0 = pure []
  | otherwise = do
      b <- readIORef ref
      if b <= 0
        then pure []
        else do writeIORef ref (b - 1)
                extractNFromDBCore db ref cache n mlen d bud visits eid

-- | The total expansion budget ('maxExtractNodes') bounds the search work on
-- dense/cyclic graphs; results are truncated rather than the search exploding.
extractNFromDBCore :: SqlBackend db => db -> IORef Int -> (IORef (IntMap.IntMap (Maybe EClass)), IORef (IntMap.IntMap EClassId)) -> Int -> Int -> Int -> Int -> IntMap.IntMap Int -> EClassId -> IO [Fix SRTree]
extractNFromDBCore db ref cache n mlen d bud visits eid = do
  let visits' = IntMap.insertWith (+) eid 1 visits
  if visits' IntMap.! eid > maxClassVisits
    then pure []
    else do
      mPage <- cachedRead cache eid
      case mPage of
        Nothing -> retryCanonical visits'
        Just ec -> do
          let best  = _best (_info ec)
              -- the cost-best e-node (usually the natural/terminal one) first,
              -- terminals before deep junk: cycle e-nodes must not starve the
              -- enumeration of the natural trees
              nodes = sortOn (\en -> (if en == best then 0 else 1, length (eChildren en)))
                             (Set.toList (_eNodes ec))
          case nodes of
            [] -> retryCanonical visits'
            _  -> concat <$> go n d bud visits' nodes
  where
    -- a merged-away id has no page (or an emptied one): retry at its
    -- canonical root. The visit budget bounds canonical-chain loops.
    retryCanonical v = do
      eid' <- cachedCanon eid
      if eid' == eid then pure [] else extractNFromDBVis db ref cache n mlen d bud v eid'
    -- per-call caches: the same classes (and the same canonical redirects of
    -- merged-away ids) are revisited through many paths; reading/decoding each
    -- page and resolving each canonical once keeps the traversal cheap
    cachedRead c e = do
      cm <- readIORef (fst c)
      case IntMap.lookup e cm of
        Just v  -> pure v
        Nothing -> do
          mp <- readPage db e
          let v = fmap (\p -> decode p :: EClass) mp
          modifyIORef' (fst c) (IntMap.insert e v)
          pure v
    cachedCanon e = do
      cm <- readIORef (snd cache)
      case IntMap.lookup e cm of
        Just c  -> pure c
        Nothing -> do
          c <- canonicalEidDB db e
          modifyIORef' (snd cache) (IntMap.insert e c)
          pure c
    small t = mlen <= 0 || exprSize t <= mlen
    go _ _ _ _ [] = pure []
    go _ 0 _ _ _  = pure []
    go n' d' b v nodes@(node:ns)
      | b <= 0 = pure []
      | otherwise = do
      -- every e-node gets an equal share of the remaining budget slice
      let bSlice = max 1 (b `div` length nodes)
      tt <- case node of
              EVar ix     -> pure [Fix (Var ix)]
              EParam ix   -> pure [Fix (Param ix)]
              EConst x    -> pure [Fix (Const x)]
              EUni f t    -> do ts <- extractNFromDBVis db ref cache n' mlen (d' - 1) bSlice v t
                                pure $ filter small (Prelude.map (Fix . Uni f) ts)
              EBin op l r -> do l' <- extractNFromDBVis db ref cache n' mlen (d' - 1) (max 1 (bSlice `div` 2)) v l
                                r' <- extractNFromDBVis db ref cache n' mlen (d' - 1) (max 1 (bSlice `div` 2)) v r
                                pure [t | [li, ri] <- crossBySize n (sizeBudget mlen (if op == Mul then 0 else 1))
                                                 [annotateBin op l', annotateBin op r']
                                     , let t = Fix (Bin op li ri), small t]
              ENAry op xs -> do let ys = expandedList xs
                                    bEach = max 1 (bSlice `div` max 1 (length ys))
                                tss <- forM ys $ \y -> extractNFromDBVis db ref cache n' mlen (d' - 1) bEach v y
                                pure [t | comb <- crossBySize n (sizeBudget mlen (if op == EMul then 0 else length ys - 1))
                                                 (map (annotateNAry op) tss)
                                     , let t = naryTreeOp op comb, small t]
      let n'' = n' - length tt
      if n'' <= 0
        then pure [tt]
        else (tt :) <$> go n'' d' (max 0 (b - bSlice)) v ns   -- sibling e-nodes share the depth level

-- * Permutations of sum and product children

-- | Parses the optional arguments of @getNExprs@: the permutation mode
-- (@off@ = one row per expression, @permutations@ = one row per distinct
-- ordering of the children of every sum/product), the display options
-- @div@ and @sqr@ (see 'showExprOpts'), and @maxlen=NNN@ (maximum expression
-- size, 0 = no limit; size as in 'exprSize'), longer expressions are pruned
-- during the enumeration, so they do not consume the row budget).
parseDisplayArgs :: [String] -> Either String (Bool, Bool, Bool, Int)
parseDisplayArgs = foldM step (False, False, False, 0)
  where
    step (p, d, s, ml) tok = case map toLower tok of
      m | m `elem` ["off", "none", "false", "no"] -> Right (False, d, s, ml)
        | m `elem` ["permutations", "permute", "perms", "on", "true", "yes"] -> Right (True, d, s, ml)
        | m == "div" -> Right (p, True, s, ml)
        | m == "sqr" -> Right (p, d, True, ml)
        | "maxlen=" `isPrefixOf` m -> case readMaybe (drop 7 m) of
            Just v | v >= 0 -> Right (p, d, s, v)
            _ -> Left ("invalid maxlen value '" <> tok <> "': expected maxlen=NNN")
        | otherwise -> Left ("unknown option '" <> tok <> "': use off|permutations, div, sqr, maxlen=NNN")

-- | Renders a tree like 'showExpr' with optional display rewrites: @div@
-- renders @Recip@ factors inside a product as divisions (@x * Recip(y)@ is
-- shown as @(x / y)@), @sqr@ renders squares as @SQR(x)@ instead of
-- @(x ^ 2.0)@. With both options off this is exactly 'showExpr'.
showExprOpts :: Bool -> Bool -> Fix SRTree -> String
showExprOpts False False = showExpr
showExprOpts asDiv asSqr = go
  where
    go (Fix (Var ix))   = 'x' : show ix
    go (Fix (Param ix)) = 't' : show ix
    go (Fix (Const c))  = show c
    go (Fix (Y ix))     = 'y' : show ix
    -- same rewrites as Data.SRTree.Print.removeProtection
    go (Fix (Uni SqrtAbs t))    = go (Fix (Uni Sqrt (Fix (Uni Abs t))))
    go (Fix (Uni LogAbs t))     = go (Fix (Uni Log (Fix (Uni Abs t))))
    go (Fix (Uni Square t))     = go (Fix (Bin Power t (Fix (Const 2))))
    go (Fix (Uni Cube t))       = go (Fix (Bin Power t (Fix (Const 3))))
    go (Fix (Bin PowerAbs l r)) = go (Fix (Bin Power (Fix (Uni Abs l)) r))
    go (Fix (Bin AQ l r))       = go (Fix (Bin Div l (Fix (Uni Sqrt (Fix (Bin Add (Fix (Const 1)) (Fix (Bin Mul r r))))))))
    -- sqr: x ^ 2 as SQR(x)
    go (Fix (Bin Power t (Fix (Const c)))) | asSqr, c == 2 = "SQR(" <> go t <> ")"
    -- div: flatten products containing Recip factors into num/denominator
    go t@(Fix (Bin Mul _ _)) | asDiv, any isRec (flattenMul t) = renderChain (flattenMul t)
    go (Fix (Uni f t))    = show f <> "(" <> go t <> ")"
    go (Fix (Bin op l r)) = "(" <> go l <> " " <> showOp op <> " " <> go r <> ")"
    isRec (Fix (Uni Recip _)) = True
    isRec _ = False
    flattenMul (Fix (Bin Mul l r)) = flattenMul l ++ flattenMul r
    flattenMul x = [x]
    -- each Recip factor renders as a division appended to the factor right
    -- before it (or 1 when it comes first); consecutive Recips chain as
    -- repeated division: Mul[x, y, Recip z] renders as x * (y / z),
    -- Mul[x, Recip z, y] as (x / z) * y, Mul[Recip z, x, y] as
    -- (1 / z) * x * y, and Mul[x, Recip z, Recip w] as ((x / z) / w) -- so
    -- permutations keep distinct renderings.
    renderChain fs = case foldl step [] fs of
      [u] -> u
      us  -> "(" <> intercalate " * " (reverse us) <> ")"
      where
        step segs (Fix (Uni Recip r)) = case segs of
          (prev : rest) -> ("(" <> prev <> " / " <> go r <> ")") : rest
          []            -> ["(1 / " <> go r <> ")"]
        step segs f = go f : segs

-- | Expands each tree into its distinct sum/mul orderings when the flag is
-- set (natural order first), keeping the input as-is otherwise. At most
-- 'maxPermRows' orderings are kept per expression and at most 'maxPermScan'
-- raw candidates are examined, deduplicating as they are generated (the raw
-- cross product of nested chain orderings is factorial and must never be
-- materialised).
permuteSumMul :: Bool -> [Fix SRTree] -> [Fix SRTree]
permuteSumMul False ts = ts
permuteSumMul True  ts = concatMap (takeDistinctBy showExpr maxPermRows maxPermScan . permuteTree) ts

-- | Upper bound on the number of orderings shown per expression (a k-ary
-- sum/product has k! orderings).
maxPermRows :: Int
maxPermRows = 1000

-- | Upper bound on how many raw orderings are examined per expression before
-- giving up: a guard for expressions whose distinct orderings are few but
-- whose raw cross product is factorial (e.g. chains of repeated factors).
maxPermScan :: Int
maxPermScan = 20000

-- | Order-preserving deduplication by a printed key (O(n) via a hash set),
-- replacing the quadratic 'nub'/'nubBy' on large permutation outputs.
nubByKey :: (a -> String) -> [a] -> [a]
nubByKey key = go Set.empty
  where
    go _ [] = []
    go seen (x:xs)
      | s `Set.member` seen = go seen xs
      | otherwise           = x : go (Set.insert s seen) xs
      where s = key x

-- | Takes up to @k@ elements with distinct keys, examining at most @scan@
-- candidates (input order preserved).
takeDistinctBy :: (a -> String) -> Int -> Int -> [a] -> [a]
takeDistinctBy key k scan = go Set.empty 0 0
  where
    go _ _ _ [] = []
    go seen examined kept (x:xs)
      | kept >= k || examined >= scan = []
      | s `Set.member` seen = go seen (examined + 1) kept xs
      | otherwise           = x : go (Set.insert s seen) (examined + 1) (kept + 1) xs
      where s = key x

-- | All orderings of the children of every @+@ and @*@ node of a
-- tree, natural order first (raw candidates: the caller deduplicates and
-- caps them, see 'permuteSumMul'). Only @+@ and @*@ chains are permuted;
-- @-@, @/@, ... are kept intact (their subtrees are still permuted). Chains
-- are rebuilt right-associated, matching 'naryTreeOp', so the natural ordering
-- reproduces the extracted tree.
permuteTree :: Fix SRTree -> [Fix SRTree]
permuteTree t = t : alternatives t
  where
    alternatives tr = case tr of
      Fix (Bin Add _ _) -> chainAlts Add (flattenChain Add tr)
      Fix (Bin Mul _ _) -> chainAlts Mul (flattenChain Mul tr)
      Fix (Uni f c)     -> [ Fix (Uni f c') | c' <- permuteTree c ]
      Fix (Bin op l r)  -> [ Fix (Bin op l' r') | l' <- permuteTree l, r' <- permuteTree r ]
      _                 -> []
    chainAlts op cs =
      [ foldr1 (\a b -> Fix (Bin op a b)) combo
      | order <- permutations cs
      , combo <- mapM permuteTree order ]
    flattenChain op (Fix (Bin op' l r)) | op' == op = flattenChain op l ++ flattenChain op r
    flattenChain _ tr = [tr]

-- Helper: collect e-class IDs from an ENode (for DBGetNEclasses)
collectEClassIds :: ENode -> [EClassId]
collectEClassIds (EVar _)   = []
collectEClassIds (EParam _) = []
collectEClassIds (EConst _) = []
collectEClassIds (EUni _ t) = [t]
collectEClassIds (EBin _ l r) = [l, r]
collectEClassIds (ENAry _ m) = IntMap.keys m

-- | Collect unique terminals from all e-nodes in a class, walking children
-- through DB pages with cycle detection.
collectAllTerminals :: SqlBackend db => db -> EClassId -> [ENode] -> IO [(String, String)]
collectAllTerminals db root nodes = do
  let initTerms = concatMap nodeTerminals nodes
  goTerms IntSet.empty 0 (concatMap nodeChildIds nodes) (nub initTerms)
  where
    nodeTerminals (EVar ix)   = [("Var", "x" <> show ix)]
    nodeTerminals (EParam ix) = [("Param", "t" <> show ix)]
    nodeTerminals (EConst x)  = [("Const", show x)]
    nodeTerminals _           = []

    nodeChildIds (EUni _ t)   = [t]
    nodeChildIds (EBin _ l r) = [l, r]
    nodeChildIds (ENAry _ m)  = IntMap.keys m
    nodeChildIds _            = []

    goTerms _ _ [] terms = pure terms
    goTerms seen n (eid':rest) terms
      | n >= 200 = pure terms
      | IntSet.member eid' seen = goTerms seen n rest terms
      | otherwise = do
          mPage <- readPage db eid'
          case mPage of
            Nothing -> goTerms (IntSet.insert eid' seen) (n+1) rest terms
            Just page -> do
              let ec = decode page :: EClass
                  nodes' = Set.toList (_eNodes ec)
                  terms' = terms ++ concatMap nodeTerminals nodes'
                  children = concatMap nodeChildIds nodes'
                  seen' = IntSet.insert eid' seen
              goTerms seen' (n+1) (rest ++ children) (nub terms')

-- * Pattern matching helpers for DBTopPattern

-- | Does the pattern match the expression tree at the root?
patternMatches :: Pattern -> Pattern -> Bool
patternMatches (Fixed (Var ix)) (Fixed (Var jx))       = ix == jx
patternMatches (Fixed (Param ix)) (Fixed (Param jx))   = ix == jx
patternMatches (Fixed (Const x)) (Fixed (Const y))     = x == y
patternMatches (Fixed (Uni _ pp)) (Fixed (Uni _ tp))   = patternMatches pp tp
patternMatches (Fixed (Bin _ pl pr)) (Fixed (Bin _ tl tr)) =
  patternMatches pl tl && patternMatches pr tr
patternMatches (VarPat _) _                             = True
patternMatches (NAry _ _) (Fixed (Bin _ _ _))          = True
patternMatches (NAry _ _) (Fixed (Uni _ _))            = True
patternMatches _ _                                      = False

-- | Does the pattern match at ANY position (root or sub-expression) in the tree?
patternMatchesAny :: Pattern -> Pattern -> Bool
patternMatchesAny pat tree =
  patternMatches pat tree || any (patternMatchesAny pat) (patChildrenOf tree)

-- | Direct children of a Pattern node (for tree walking).
patChildrenOf :: Pattern -> [Pattern]
patChildrenOf (Fixed (Uni _ t))   = [t]
patChildrenOf (Fixed (Bin _ l r)) = [l, r]
patChildrenOf _                   = []

-- * Pure tree matcher: match a Pattern against a concrete Fix SRTree,
-- returning wildcard bindings. Unlike the e-graph matcher, this works
-- on a single extracted tree without loading the graph.

-- | Match a Pattern against a concrete tree, returning wildcard bindings.
-- Repeated wildcards (e.g. v0 + v0) require both occurrences to bind
-- the same subtree.
matchTree :: Pattern -> Fix SRTree -> Maybe (Map.Map Char (Fix SRTree))
matchTree pat tree = go pat tree Map.empty
  where
    go (VarPat c) t bindings = Just (Map.insertWith checkKey c t bindings)
    go Hole _ bindings = Just bindings
    go (Fixed t) (Fix t') bindings = goChildren t t' bindings
    go (NAry op ncs) (Fix (Bin bop l r)) bindings
      | naryOpMatches op bop = goNary ncs [l, r] bindings
    go _ _ _ = Nothing

    goChildren (Uni f p) (Uni f' t) bindings
      | f == f' = go p t bindings
    goChildren (Bin op pl pr) (Bin op' tl tr) bindings
      | op == op' = do
          lb <- go pl tl bindings
          go pr tr lb
    goChildren (Param ix) (Param ix') bindings
      | ix == ix' = Just bindings
    goChildren (Var ix) (Var ix') bindings
      | ix == ix' = Just bindings
    goChildren (Const x) (Const x') bindings
      | x == x' = Just bindings
    goChildren _ _ _ = Nothing

    -- Match n-ary pattern children against tree children (binary case)
    goNary [] _ bindings = Just bindings
    goNary _ [] bindings = Just bindings
    goNary (Ch p : ps) (t : ts) bindings = do
      lb <- go p t bindings
      goNary ps ts lb
    goNary (Rest c : _) ts bindings =
      -- Rest captures all remaining children as a single compound tree
      Just (Map.insertWith checkKey c (rebuildBin ts) bindings)
    goNary (MapP _ _ : ps) ts bindings = goNary ps ts bindings  -- skip MapP (rewrite targets)

    -- Rebuild a list of trees into a binary tree (for Rest variable binding)
    rebuildBin [t] = t
    rebuildBin (t : ts) = Fix (Bin Add t (rebuildBin ts))
    rebuildBin [] = Fix (Const 0)

    naryOpMatches EAdd Add = True
    naryOpMatches EMul Mul = True
    naryOpMatches _ _ = False

    -- Check that repeated wildcards bind structurally equal subtrees
    checkKey :: Fix SRTree -> Fix SRTree -> Fix SRTree
    checkKey new old
      | showExpr new == showExpr old = old
      | otherwise = old  -- keep first binding (conservative on mismatch)

-- * auxiliary functions
-- | Write back any pending dirty e-class pages (durable commit point).
flushGraphStore :: MyEGraph ()
flushGraphStore = do
  eg <- get
  liftIO (flushStore eg)

withBackend :: String -> (forall b. SqlBackend b => b -> IO a) -> IO a
withBackend spec k
  | "postgresql://" `isPrefixOf` spec || "postgres://" `isPrefixOf` spec =
      bracket (connectdb (B.pack spec)) finish (\c -> k c)
  | otherwise =
      bracket (open (T.pack spec)) close (\d -> k d)

-- | Like 'withBackend' but the connection is kept open on success: it is owned by
-- the value returned from @k@ (e.g. a paged e-graph whose page store references
-- it) and is finalised when that value is dropped. Only on exception is the
-- connection closed here.
withBackendKeepOpen :: String -> (forall b. SqlBackend b => b -> IO a) -> IO a
withBackendKeepOpen spec k
  | "postgresql://" `isPrefixOf` spec || "postgres://" `isPrefixOf` spec =
      bracketOnError (connectdb (B.pack spec)) finish (\c -> k c)
  | otherwise =
      bracketOnError (open (T.pack spec)) close (\d -> k d)

-- | Open two backend connections (egraph and fit) and run two actions, one on
-- each connection.  When both paths are identical the second connection is
-- still opened (the caller may use different subsets of each connection).
withBackendSplit :: String -> String
                 -> (forall b. SqlBackend b => b -> IO a)
                 -> (forall b. SqlBackend b => b -> IO a)
                 -> IO (a, a)
withBackendSplit egraphSpec fitSpec kEgraph kFit =
  withBackend egraphSpec $ \dbEgraph ->
    withBackend fitSpec $ \dbFit ->
      (,) <$> kEgraph dbEgraph <*> kFit dbFit

importCSV :: Loss -> String -> String -> Bool -> MyEGraph ()
importCSV dist fname hdr convertParam = cleanDB >> parseEqs >> createDB >> rebuildAllRanges
  where
    alg = getFormat fname

    toTuple :: [String] -> (String, [Double], Double)
    toTuple [eq, t, f] = (eq, Prelude.map Prelude.read $ Prelude.filter (not.null) $ splitOn ";" t, fromMaybe (-1.0/0.0) $ readMaybe f)
    toTuple xss = error $ show xss

    relabelP0 = cata alg
      where
        alg (Uni f t) = Fix (Uni f t)
        alg (Bin op l r) = Fix (Bin op l r)
        alg (Param ix) = Fix (Param 0)
        alg x = Fix x

    parseEqs :: MyEGraph ()
    parseEqs = do content <- Prelude.map (toTuple . splitOn ",") . lines <$> (liftIO $ readFile fname)
                  forM_ content $ \(eq, params, f) -> do
                    case parseSR alg (B.pack hdr) False (B.pack eq) of
                         Left _ -> pure ()
                         Right tree' -> do
                           let (tree, ps) = if convertParam then floatConstsToParam tree' else (tree', theta)
                               theta      = if convertParam then if dist==MSE then ps <> params else ps else params
                           eid <- fromTree myCost (relabelP0 tree) >>= canonical
                           -- TODO: how to import MvSR?
                           insertFitness eid f $ [VU.fromList theta]
                           runEqSat myCost rewritesParams 1
                           cleanDB


parseCSV :: Loss -> String -> String -> Bool -> IO EGraph
parseCSV dist fname hdr convertParam = do g <- (execStateT parseEqs emptyGraph) -- `evalStateT` (mkStdGen 0)
                                          pure g
  where
    alg = getFormat fname

    toTuple :: [String] -> (String, [Double], Double)
    toTuple [eq, t, f] = (eq, Prelude.map Prelude.read $ Prelude.filter (not.null) $ splitOn ";" t, fromMaybe (-1.0/0.0) $ readMaybe f)
    toTuple xss = error $ show xss

    parseEqs :: MyEGraph ()
    parseEqs = do content <- Prelude.map (toTuple . splitOn ",") . lines <$> (liftIO $ readFile fname)
                  forM_ content $ \(eq, params, f) -> do
                    case parseSR alg (B.pack hdr) False (B.pack eq) of
                         Left _ -> pure ()
                         Right tree' -> do
                           let (tree, ps) = if convertParam then floatConstsToParam tree' else (tree', theta)
                               theta      = if convertParam then if dist==MSE then ps <> params else ps else params
                           eid <- fromTree myCost tree >>= canonical
                           -- TODO: how to import MvSR?
                           insertFitness eid f $ [VU.fromList theta]
                           runEqSat myCost rewritesParams 1
                           cleanDB
getFormat :: String -> SRAlgs
getFormat = Prelude.read . Prelude.map toUpper . Prelude.last . splitOn "."

-- | Resolve an equation-format/algorithm name (e.g. \"TIR\", \"hl\", \"operon\")
-- to the 'SRAlgs' parser to use, defaulting to TIR on an unknown name.
algToAlgs :: String -> SRAlgs
algToAlgs = fromMaybe TIR . readMaybe . Prelude.map toUpper

-- | Parse the algorithm/format name accepted by the insert commands. A
-- trailing @-PARAMS@ suffix (case-insensitive, e.g. @TIR-PARAMS@) selects the
-- parameter-preserving parse mode: @t<N>@ in the input is exactly @Param N@,
-- with no per-occurrence relabeling, so repeated @tN@ labels stay shared
-- (@t0 + t0@ is one parameter with multiplicity two) and a printed form can
-- be re-inserted verbatim into its own e-class. Without the suffix the
-- parameters are relabeled per occurrence (the historical behavior).
parseInsertAlg :: String -> (SRAlgs, Bool)
parseInsertAlg alg
  | "-PARAMS" `isSuffixOf` Prelude.map toUpper alg =
      (algToAlgs (Prelude.take (Prelude.length alg - Prelude.length ("-PARAMS" :: String)) alg), False)
  | otherwise = (algToAlgs alg, True)





convert :: String -> Output -> String -> IO ()
convert fname out hdr = do
  let alg = getFormat fname
  content <- Prelude.map (toTuple . splitOn ",") . lines <$> readFile fname
  forM_ content $ \(eq, params, f) -> do
    case parseSR alg (B.pack hdr) False (B.pack eq) of
          Left _ -> pure ()
          Right tree -> do
            putStr (showOutput out tree)
            putChar ','
            putStr params
            putChar ','
            putStrLn f
  where
    toTuple :: [String] -> (String, String, String)
    toTuple [eq, t, f] = (eq, t, f)
    toTuple xss = error $ show xss

getParents False _ ecs = pure ecs
getParents True  p ecs = IntSet.toList <$> getParentsOf p (IntSet.fromList ecs) 300000 ecs

isBest (e', en') = do e <- canonical e'
                      best <- gets (_best . _info . (IntMap.! e) . _eClass) >>= canonize
                      en <- canonize en'
                      pure (en == best)

getParentsOf :: (EClass -> Bool) -> IntSet.IntSet -> Int -> [EClassId] -> MyEGraph IntSet.IntSet
getParentsOf p visited n queue | IntSet.size visited >= n || null queue = pure visited
getParentsOf p visited n queue =
   do parents'     <- IntSet.unions <$> Prelude.mapM (\e -> canonical e >>= canonizeParents) queue

      grandParents <- getParentsOf p ((visited <> parents')) n (IntSet.toList parents')
      pure (visited <> grandParents)
   where
      filterUneval uneval = IntSet.filter (`IntSet.notMember` uneval)
      isNew ec (e, en) = ec `Prelude.elem` (eChildren en) && (e `IntSet.notMember` visited)
      canonizeParents ec = do ecl <- gets ((IntMap.! ec) . _eClass)
                              let parents' = Set.toList . Set.filter (isNew ec) $ _parents ecl
                              parents <- Prelude.map fst <$> filterM isBest parents'
                              pure (IntSet.fromList parents)

isLeft (Left _)   = True
isLeft _          = False
fromLeft (Left x) = x
fromLeft _        = undefined

collectWildcards :: Pattern -> [(Char, String)]
collectWildcards = Map.toAscList . Map.fromList . go
  where
    go (VarPat c) = [(c, 'v' : show (fromEnum c - 65))]
    go (Fixed (Uni _ t)) = go t
    go (Fixed (Bin _ l r)) = go l ++ go r
    go (Fixed _) = []
    go Hole = []
    go (NAry _ ncs) = concatMap goNChild ncs
    goNChild (Ch p) = go p
    goNChild (Rest c) = [(c, 'v' : show (fromEnum c - 65))]
    goNChild (MapP p _) = go p

getAllTokensFrom :: Map.Map Pattern (Int, Double) -> [EClassId] -> MyEGraph (Map.Map Pattern (Int, Double))
getAllTokensFrom counts [] = pure $ Map.map (\(v1, v2) -> (v1, v2/fromIntegral v1)) counts
getAllTokensFrom counts (x:xs) = do fit' <- getFitness x
                                    case fit' of
                                      Nothing -> getAllTokensFrom counts xs
                                      Just fit -> do tokens <- Map.map (,fit) <$> getAllTokens x
                                                     getAllTokensFrom (Map.unionWith addTuple tokens counts) xs

getAllPatternsFrom :: (Int -> Bool) -> Map.Map Pattern (Int, Double) -> [EClassId] -> MyEGraph (Map.Map Pattern (Int, Double))
getAllPatternsFrom pSz counts []     = pure $ Map.map (\(v1, v2) -> (v1, v2/fromIntegral v1)) counts
getAllPatternsFrom pSz counts (x:xs) = do fit' <- getFitness x 
                                          case fit' of 
                                            Nothing -> getAllPatternsFrom pSz counts xs
                                            Just fit -> do
                                                         pats <- Map.map (,fit) <$> getAllPatterns pSz x
                                                         getAllPatternsFrom pSz (Map.unionWith addTuple pats counts) xs

relabelVarPat :: Pattern -> Pattern
relabelVarPat t = alg t `evalState` 65
   where
      alg :: Pattern -> State Int Pattern
      alg (VarPat _) = do ix <- Control.Monad.State.Strict.get; Control.Monad.State.Strict.modify (+1); pure (VarPat $ toEnum ix)
      alg (Fixed (Uni f t')) = do t <- alg t'; pure $ Fixed (Uni f t)
      alg (Fixed (Bin op l' r')) = do l <- alg l'; r <- alg r'; pure $ Fixed (Bin op l r)
      alg pt                   = pure pt

lenPat :: Pattern -> Int
lenPat (Fixed (Uni _ t)) = 1 + lenPat t
lenPat (Fixed (Bin _ l r)) = 1 + lenPat l + lenPat r
lenPat _ = 1

countPattern pat = do
  ecs' <- (Prelude.map fromLeft . Prelude.filter isLeft . Prelude.map snd) <$> match pat
  ecs <- Prelude.mapM canonical ecs'
                    >>= getEvaluated
  pure (pat, IntSet.size ecs)

getEvaluated ecs = getParentsOf (const True) (IntSet.fromList ecs) 500000 ecs

getAllPatterns :: ClassStore m => (Int -> Bool) -> EClassId -> EGraphST m (Map.Map Pattern Int)
getAllPatterns pSz eid = do
   eid' <- canonical eid
   best <- gets (_best . _info . (IntMap.! eid') . _eClass)
   case best of
      EVar ix     -> pure $ Map.fromList [(VarPat 'A', 1), (Fixed (Var ix), 1)]
      EParam ix   -> pure $ Map.fromList [(VarPat 'A', 1), (Fixed (Param ix), 1)]
      EConst x    -> pure $ Map.fromList [(VarPat 'A', 1), (Fixed (Const x), 1)]
      EUni f t    -> do pats <- Map.filterWithKey (\k _ -> (pSz . lenPat) k) <$> getAllPatterns pSz t
                        pure $ Map.insertWith (+) (VarPat 'A') 1 
                             $ Map.mapKeysWith (+) (\t' -> Fixed (Uni f t')) pats
      EBin op l r | l==r -> do pats <- Map.filterWithKey (\k _ -> (pSz . lenPat) k) <$> getAllPatterns pSz l
                               pure $ Map.insertWith (+) (VarPat 'A') 1 $ Map.mapKeysWith (+) (\t' -> Fixed (Bin op t' t')) pats
                  | otherwise -> do patsL <- Map.filterWithKey (\k _ -> (pSz . lenPat) k) <$> getAllPatterns pSz l
                                    patsR <- Map.filterWithKey (\k _ -> (pSz . lenPat) k) <$> getAllPatterns pSz r
                                    pure $ Map.fromList $ (VarPat 'A', 1) : [(relabelVarPat $ Fixed (Bin op l' r'), min vl vr) | (l', vl) <- Map.toList patsL, (r', vr) <- Map.toList patsR]
      ENAry op xs -> do pats <- Prelude.mapM (\c -> filterPat pSz <$> getAllPatterns pSz c) (expandedList xs)
                        pure $ Map.insertWith (+) (VarPat 'A') 1 $ combineAll pats
                        where
                          filterPat pSz' = Map.filterWithKey (\k _ -> (pSz' . lenPat) k)
                          combineAll []     = Map.empty
                          combineAll [p]    = p
                          combineAll (p:ps) = filterPat pSz $ combineBin p (combineAll ps)
                          combineBin pL pR  = Map.fromList
                            [(relabelVarPat $ Fixed (Bin (toOp op) l' r'), min vl vr)
                            | (l', vl) <- Map.toList pL, (r', vr) <- Map.toList pR]

getAllTokens :: ClassStore m => EClassId -> EGraphST m (Map.Map Pattern Int)
getAllTokens eid = do
  eid' <- canonical eid
  best <- gets (_best . _info . (IntMap.! eid') . _eClass)
  case best of
    EVar ix -> pure $ Map.singleton (Fixed (Var ix)) 1
    EParam ix -> pure $ Map.singleton (Fixed (Param ix)) 1
    EConst x -> pure $ Map.singleton (Fixed (Const x)) 1
    EUni f t -> do pats <- getAllTokens t
                   pure $ Map.insertWith (+) (Fixed (Uni f (VarPat 'A'))) 1 pats
    EBin op l r -> do patsL <- getAllTokens l
                      patsR <- getAllTokens r
                      pure $ Map.insertWith (+) (Fixed (Bin op (VarPat 'A') (VarPat 'B'))) 1
                           $ Map.unionWith (+) patsL patsR
    ENAry op xs -> do pats <- Prelude.mapM getAllTokens (expandedList xs)
                      pure $ Map.insertWith (+) (Fixed (Bin (toOp op) (VarPat 'A') (VarPat 'B'))) 1
                           $ Map.unionsWith (+) pats

isNotTrivial :: ClassStore m => Int -> EClassId -> EGraphST m Bool
isNotTrivial n ec = do
  c <- gets (_consts . _info . (IntMap.! ec) . _eClass)
  m <- gets (_size . _info . (IntMap.! ec) . _eClass)
  pure (c == NotConst && m >= n)
removeNotTrivial :: ClassStore m => Int -> [EClassId] -> EGraphST m [EClassId]
removeNotTrivial n [] = pure []
removeNotTrivial n (ec:ecs) = do
  b <- isNotTrivial n ec
  ecs' <- removeNotTrivial n ecs
  pure $ if b then (ec:ecs') else ecs'

refitChanged (dist, trainDatas, testData) = do
  ids <- gets (_refits . _eDB) >>= Prelude.mapM canonical . IntSet.toList >>= pure . nub
  modify' $ over (eDB . refits) (const IntSet.empty)
  forM_ ids $ \ec -> do t <- relabelParams <$> getBestExpr ec
                        let dataTrainsVals = Prelude.zip trainDatas testData
                        response <- forM dataTrainsVals $ \(dt, dv) -> fitnessFunRep 100 dist dt t
                        let f = Prelude.minimum (Prelude.map fst response)
                            thetas = Prelude.map snd response
                        insertFitness ec f thetas
                        let mdl_train  = Prelude.maximum $ Prelude.map (\(theta, (x, y, mYErr)) -> mdlMetric dist mYErr x y theta t) $ Prelude.zip thetas trainDatas
                        insertDL ec mdl_train


mapOfNames :: (Int -> Bool) -> IntMap.IntMap (Int, Int, Int) -> IntMap.IntMap (Int, Int)
mapOfNames maxSz m' =
  let m = IntMap.toList $ IntMap.filter (\(cnt,ps,sz) -> cnt > 1 && maxSz sz) m'
  in IntMap.fromList $ Prelude.zipWith (\(k, (a,b,c)) ix -> (k, (b,ix))) m [0..]

extractEClassList :: ClassStore m => EClassId -> EGraphST m (IntMap.IntMap (Int, Int, Int))
extractEClassList ec' = do
  ec   <- canonical ec'
  best <- gets (_best . _info . (IntMap.! ec) . _eClass) >>= canonize
  mec_b <- gets ((HM.!? best) . _eNodeToEClass)
  case mec_b of
    Nothing   -> pure IntMap.empty
    Just ec_b' -> do ec_b <- canonical ec_b'
                     case best of
                        EUni _ t   -> do m <- extractEClassList t
                                         sm <- createSingle ec_b t t m True
                                         pure $ IntMap.unionWith merge sm m
                        EBin _ l r -> do m1 <- extractEClassList l
                                         m2 <- extractEClassList r
                                         let m = IntMap.unionWith merge m1 m2
                                         sm <- createSingle ec_b l r m False
                                         pure $ IntMap.unionWith merge sm m
                        EParam _   -> pure (IntMap.singleton ec_b (1, 1, 1))
                        ENAry op xs -> do
                          let chs = expandedList xs
                          ms <- Prelude.mapM extractEClassList chs
                          let m = IntMap.unionsWith merge ms
                              (bTot, szTot) = foldr (\c (bs, ss) -> let (_, b, sz) = m IntMap.! c in (bs + b, ss + sz)) (0, 0) chs
                          pure $ IntMap.insertWith merge ec_b (1, bTot, szTot + 1) m
                        _         -> pure (IntMap.singleton ec_b (1, 0, 1))
  where
    merge (count1, ps1, sz1) (count2, ps2, sz2) = (count1+count2, ps1, sz1)
    createSingle ec_b l' r' m uni = do
      l <- canonical l'
      r <- canonical r'
      let (_, b1, sz1) = m IntMap.! l
          (_, b2, sz2) = m IntMap.! r
      pure $ if uni
                then IntMap.singleton ec_b (1, b1, sz1+1)
                else IntMap.singleton ec_b (1, b1 + b2, sz1+sz2+1)

-- | Copy @dataset_fit@ and @expression_index@ rows from the egraph DB (where
-- 'importEqs' writes them on a single connection) into the fit DB, so split-DB
-- queries (report/top/optimize read the fit DB) see the imported fitness.
copyFitRows :: (SqlBackend eg, SqlBackend fit) => eg -> Int -> fit -> Int -> IO ()
copyFitRows egDb _egDs fitDb fitDs = do
  dsRows <- queryDb egDb
    "SELECT eid, fitness, dl, theta, size, evaluated, fitted, stale FROM dataset_fit"
    []
  forM_ dsRows $ \row -> case row of
    [eid, fit, dl, th, sz, ev, fd, st] ->
      runDb fitDb
        "INSERT OR REPLACE INTO dataset_fit \
        \(dataset_id, eid, fitness, dl, theta, size, evaluated, fitted, stale) \
        \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
        [ SqlInteger (fromIntegral fitDs)
        , eid, fit, dl, th, sz, ev, fd, st ]
    _ -> pure ()
  ixRows <- queryDb egDb
    "SELECT expression_key, eclass, dataset_id FROM expression_index"
    []
  forM_ ixRows $ \row -> case row of
    [ek, ec, _] ->
      runDb fitDb
        "INSERT OR REPLACE INTO expression_index (expression_key, eclass, dataset_id) VALUES (?, ?, ?)"
        [ ek, ec, SqlInteger (fromIntegral fitDs) ]
    _ -> pure ()
