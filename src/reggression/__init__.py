import atexit
from contextlib import contextmanager
from threading import Lock
from typing import Iterator, List
from io import StringIO

import csv
import ctypes
import os
import tempfile

import numpy as np
import pandas as pd

# GHC auto-initializes the RTS when the shared library is loaded (during the
# _binding import below) and reads the GHCRTS env var for flags; if unset,
# defaults are used. Set a default here so the embedded runtime uses tighter GC
# (-F lower heap growth factor, -A smaller nursery): out-of-core eqsat reads
# every class body, and GHC otherwise keeps a large reserved heap high-water
# mark (which it does not return to the OS), inflating RSS.
if os.environ.get("GHCRTS") is None:
    os.environ["GHCRTS"] = "-F1.2"

from ._binding import (
    unsafe_hs_reggression_version,
    unsafe_hs_reggression_main,
    unsafe_hs_reggression_run,
    unsafe_hs_reggression_init,
    unsafe_hs_reggression_exit,
)

def _preload_peer_ffi(pkg_name: str) -> None:
    """Best-effort load a sibling package's GHC shared library.

    GHC hosts a single RTS per process and does not safely support a Haskell
    shared library being dlopen'd *after* the RTS has been initialized/used
    (e.g. importing ``eggp`` after a reggression query). Loading the peer
    binding here keeps both Haskell libraries mapped before the first Haskell
    call, independent of Python import order.
    """
    try:
        import glob
        import importlib.util
        spec = importlib.util.find_spec(pkg_name)
        if spec is None or not spec.origin:
            return
        pkg_dir = os.path.dirname(spec.origin)
        for pattern in ("_binding*.so", "_binding*.dylib", "_binding*.pyd"):
            for path in glob.glob(os.path.join(pkg_dir, pattern)):
                try:
                    ctypes.CDLL(path, mode=getattr(ctypes, "RTLD_GLOBAL", 0))
                    return
                except OSError:
                    continue
    except Exception:
        return


_preload_peer_ffi("eggp")

VERSION: str = "2.8.1"


_hs_rts_init: bool = False
_hs_rts_lock: Lock = Lock()


def hs_rts_exit() -> None:
    global _hs_rts_lock
    with _hs_rts_lock:
        unsafe_hs_reggression_exit()


@contextmanager
def hs_rts_init(args: List[str] = []) -> Iterator[None]:
    global _hs_rts_init
    global _hs_rts_lock
    with _hs_rts_lock:
        if not _hs_rts_init:
            _hs_rts_init = True
            unsafe_hs_reggression_init(args)
            atexit.register(hs_rts_exit)
    yield None


def version() -> str:
    with hs_rts_init():
        return unsafe_hs_reggression_version()


def main(args: List[str] = []) -> int:
    with hs_rts_init(args):
        return unsafe_hs_reggression_main()

def reggression_run(myCmd : str, dataset : str, testData : str, loss : str, loadFrom : str, dumpTo : str, parseCSV : str, parseParams : int, calcDL : int, calcFit : int, varnames : list) -> str:
    with hs_rts_init(["reggression", "+RTS", "-F1.2", "-RTS"]):
        return unsafe_hs_reggression_run(myCmd, dataset, testData, loss, loadFrom, dumpTo, parseCSV, parseParams, calcDL, calcFit, varnames)

def _ruleset_arg(ruleset):
    """Normalize a ruleset spec into its command-string form.

    Accepts a builtin rule set name ("default", "params", "simple",
    "constant", "basic", "fun", "merge-only"), "@FILE" with one rule per
    line ("#" comments), a single rule string, or a list of rule strings
    (joined with ";").
    """
    if isinstance(ruleset, (list, tuple)):
        return "; ".join(str(r) for r in ruleset)
    return str(ruleset)

class Reggression():
    """ Starts up the r🥚ression engine.

    Parameters
    ----------
    dataset : str
        Filename of the training dataset in csv format.

    testData : str
        Filename of the test set in csv format.

    loss : {"MSE", "LOG10", "MAE", "MAPE", "Gaussian", "Bernoulli", "Poisson", "LeastSquares", "Pinball"}, default="MSE"
        Loss function used to evaluate the expressions:
        - MSE: mean squared error (regression).
        - LOG10: log10-scale squared error (regression, multiplicative noise).
        - MAE: mean absolute error (regression, robust to outliers).
        - MAPE: mean absolute percentage error (regression, scale-independent).
        - Gaussian: Gaussian negative log-likelihood (regression, fits noise term).
        - Bernoulli: Bernoulli negative log-likelihood (binary classification).
        - Poisson: Poisson negative log-likelihood (count data).
        - LeastSquares: least-squares as negative log-likelihood (regression, no noise term).
        - Pinball: quantile/pinball loss (quantile regression). Uses `pinball_tau`.

    pinball_tau : float, default=0.5
        Quantile to minimize when `loss` is "Pinball". Must be a value
        between 0 and 1 (exclusive).

    loadFrom : str, default=""
        If not empty, it will load an e-graph and resume the search.
        The user must ensure that the loaded e-graph is from the same
        dataset and loss function.

    parseCSV : str
        CSV file with expressions to be loaded instead of an e-graph file.
        The CSV must follow the format expression,parameters,fitness
        and the filename extension must be the name of the algorithm from
        which the expressions were generated, one of:
        - tir (works for TIR and ITEA)
        - hl (HeuristicLab)
        - operon (Operon)
        - bingo (BINGO)
        - gomea (GP-GOMEA)
        - pysr (PYSR)
        - sbp (SBP)
        - eplex (works for EPLEX, FEAT, BRUSH)

    parseParams : bool, default=True
        Whether to extract the parameters values from the
        expression in the CSV file.

    Examples
    --------
    >>> from reggression import Reggression
    >>> egg = PyReggression("data.csv", loadFrom="myData.egraph")
    >>> egg.top(10)
    """
    def __init__(self, dataset, testData="", loss="MSE", loadFrom="", parseCSV="", parseParams=True, refit=False, simpleOutput=False, dataset_name="", db="", fitDb="", pinball_tau=0.5):
        losses = ["MSE", "LOG10", "Gaussian", "Bernoulli", "Poisson", "MAE", "MAPE", "LeastSquares", "Pinball"]
        if loss not in losses:
            raise ValueError('loss must be one of ', losses)
        if loss == "Pinball" and (pinball_tau <= 0 or pinball_tau >= 1):
            raise ValueError('pinball_tau must be a value between 0 and 1')
        if len(dataset) == 0:
            raise ValueError('you must provide a dataset filename')
        if not os.path.isfile(dataset):
            raise ValueError('dataset does not exist')
        if not isinstance(parseParams, bool):
            raise ValueError('parseParams must be a boolean')
        if not isinstance(refit, bool):
            raise ValueError('refit must be a boolean')
        self.dataset = dataset
        self.dataset_name = dataset_name if dataset_name else os.path.splitext(os.path.basename(dataset))[0]
        self.testData = testData
        self.loss = loss
        self.pinball_tau = pinball_tau
        self.loadFrom = loadFrom
        self.parseCSV = parseCSV
        self.parseParams = int(parseParams)
        self.refit = refit
        self.simpleOutput = simpleOutput
        if db:
            self.db = db
            self._db_is_temp = False
            # DB-only mode: commands open their own SQLite connections.
            print("Using DB-backed mode: " + db)
        else:
            # default to a temp SQLite DB so db-native methods (insert/top/...)
            # always have a valid target
            tmp = tempfile.NamedTemporaryFile(delete=False, suffix=".db",
                                              dir=os.getcwd())
            self.db = tmp.name
            self._db_is_temp = True
            tmp.close()
            print("Welcome to r🥚ression")
        self.fitDb = fitDb

        df = pd.read_csv(dataset)
        self.varnames = ','.join(df.columns)
    def __del__(self):
        if getattr(self, "_db_is_temp", False):
            try:
                os.remove(self.db)
            except OSError:
                pass
    @property
    def loss_arg(self):
        if self.loss == "Pinball":
            return f"Pinball {self.pinball_tau}"
        return self.loss
    def set_simple_output(self, b):
        '''
        Sets to simple output when printing a dataframe.
        This will select only the e-class id, latex, fitness columns.

        Parameters
        ----------

        b : bool
            Whether to set simple output
        '''
        self.simpleOutput = b

    def set_varnames(self, names):
        self.varnames = ','.join(names)

    def runQuery(self, query, df=True):
        '''  Runs a query.

        Parameters
        ----------

        query : str
            A string with the query to send to r🥚ression.

        df : bool, default=True
            Whether the query returns a DataFrame.
        '''
        # DB-native: pass empty loadFrom/dumpTo (skip binary round-trip)
        csv_data = reggression_run(query, self.dataset, self.testData, self.loss_arg, "", "", self.parseCSV, self.parseParams, 0, 0, self.varnames)
        if df and len(csv_data) > 0:
            csv_io = StringIO(csv_data.strip())
            self.results = pd.read_csv(csv_io, header=0)
        else:
            self.results = pd.DataFrame() if df else csv_data
        cols = self.results.columns if df else []
        if self.simpleOutput and all(['Id' in cols, 'Latex' in cols, 'Fitness' in cols]):
            return self.results[['Id', 'Latex', 'Fitness']]
        return self.results

    def _dbSpec(self):
        """Return the db:fitDb spec string for DB-native commands."""
        return f"{self.db}:{self.fitDb}" if self.fitDb else self.db

    def top(self, n=5, filters=[], criteria="fitness", pattern="", isRoot=False, negate=False, ci=False, dataPath=None):
        ''' Returns the top-n expressions following a certain criteria.

        Parameters
        ----------

        n : int, default=5
            Returns a DataFrame with the top-n expressions

        filters : list[str], default=[]
            A list of filters in the format "criteria op number"
            where criteria can be 'size' (number of symbols in the expression),
            'parameters' (number of numerical parameters), or 'cost' (complexity cost),
            op is one of <,<=,>,>=,=
            E.g., ["size < 10", "parameters > 2", "cost=5"]

        criteria : {"fitness", "dl"}, default="fitness"
            Whether to sort the expressions by fitness (maximization) or description length (minimization).

        pattern : str, default=""
            A pattern that must be part of the expressions. The syntax
            should follow a mathematical expression where x0, x1, ... is one
            of the variables, t0, t1, ... is one of the parameters, and
            v0, v1, v2, ... is a pattern variable (match all).
            E.g., t0 * x0 will match only this single expression
            v0 * x0 will match any expression multiplied by x0 (t0 * x0, sin(x0 + t1) * t0 * x0)
            v0 ** v0 will match any expression to the power of itself (x0^x0, (x0 + t0)^(x0 + t0))

        isRoot : bool, default=False
            Whether the matched expression should match the pattern at the root.
            E.g., v0 + v1 will match x0 + (t0 * x1) but not (x0 + t0) * x1.

        negate : bool, default=False
           Whether to retrieve expressions NOT matching the pattern

        ci : bool, default=False
           Whether to append profile-likelihood confidence intervals for the
           parameters of each expression (uses the loss of this session and
           the data CSV to compute them).

        dataPath : str, default=None
           CSV used to compute the CIs. If None, uses self.dataset.

        '''
        if criteria not in ["fitness", "dl"]:
            raise ValueError('criteria must be either fitness or dl')
        if not isinstance(isRoot, bool):
            raise TypeError('isRoot must be a boolean')
        if not isinstance(negate, bool):
            raise TypeError('negate must be a boolean')

        if not pattern:
            cistr = " with ci" if ci else ""
            dataStr = f" data {dataPath or self.dataset}" if ci else ""
            filterStr = " " + " ".join(f"[{f}]" for f in filters) if filters else ""
            query = f"top {self._dbSpec()} {self.dataset_name} {n}{filterStr}{cistr}{dataStr}"
            return self.runQuery(query)
        else:
            rootStr = " root" if isRoot else ""
            notStr = " not" if negate else ""
            cistr = " ci" if ci else ""
            dataStr = f" data {dataPath or self.dataset}" if ci else ""
            query = f"top-pattern {self._dbSpec()} {self.dataset_name} {n} {pattern}{rootStr}{notStr}{cistr}{dataStr}"
            return self.runQuery(query)

    def distribution(self, filters=[], limitedAt=25, dsc=True, byFitness=True, atLeast=1000, fromTop=5000):
        ''' Returns the distribution of the top patterns following a certain criteria.

        Parameters
        ----------

        filters : list[str], default=[]
            A list of filters limiting the size of the pattern
            following the format "size op number"
            where op is one of <,<=,>,>=,=
            E.g., ["size < 10", "parameters > 2", "cost=5"]

        limitedAt : int, default=25
            The maximum number of patterns to display.

        dsc : bool, default=True
            Whether to sort the patterns in ascending or descending order

        byFitness : bool, default=True
            Whether to sort the patterns by fitness or frequency of occurrence

        atLeast : int, default=1000
            The minimum frequency of the pattern

        fromTop : int, default=5000
            The size of the subset of expressions to extract the pattern.
            This value shouldn't be more than 10000 due to the exponential
            number of possible patterns.
        '''
        if not isinstance(dsc, bool):
            raise TypeError('dsc must be a boolean')
        if not isinstance(byFitness, bool):
            raise TypeError('byFitness must be a boolean')
        if fromTop > 10000:
            raise ValueError('fromTop should be less than 10000')

        n = min(fromTop, 10000)
        query = f"distribution-pattern {self._dbSpec()} {self.dataset_name} {n}"
        return self.runQuery(query)
    def modularity(self, n, filters=["> 1"], byFitness=True):
        ''' Returns the top-N equations presenting repeated patterns with size defined by filters.

        Parameters
        ----------

        n : int
            Number of top equations to return.

        filters : list[str], default=[]
            A list of filters limiting the size of the pattern
            following the format "size op number"
            where op is one of <,<=,>,>=,=
            E.g., ["size < 10", "parameters > 2", "cost=5"]

        byFitness : bool, default=True
            Whether to sort the patterns by fitness or frequency of occurrence
        '''
        query = f"modularity {self._dbSpec()} {self.dataset_name} {min(n, 10000)}"
        return self.runQuery(query)
    def countPattern(self, pattern):
        ''' Count the frequency of a certain pattern

        Parameters
        ----------

        pattern : str
            Pattern that should be counted
        '''
        query = f"count-pattern {self._dbSpec()} {self.dataset_name} {pattern} 10000"
        return self.runQuery(query, df=False)
    def report(self, n, ci=False):
        ''' Detailed report of e-class n

        Parameters
        ----------
        n : int
            E-class id of the e-class
        ci : bool, default=False
            Whether to include profile-likelihood confidence intervals
        '''
        cistr = " with ci" if ci else ""
        test = self.testData if self.testData else "-"
        return self.runQuery(f"report {self._dbSpec()} {self.dataset_name} {self.dataset} {test} {n}{cistr} {self.loss_arg}")
    def optimize(self, n, ci=False):
        ''' (re)optimize e-class n

        Parameters
        ----------
        n : int
            E-class id of the e-class
        ci : bool, default=False
            Whether to include profile-likelihood confidence intervals
        '''
        cistr = " with ci" if ci else ""
        return self.runQuery(f"optimize {self._dbSpec()} {self.dataset_name} {self.dataset} {n}{cistr} {self.loss_arg}", df=False)
    def eqsat(self, n=1, ruleset="default"):
        ''' run n steps of equality saturation

        Parameters
        ----------

        n : int, default=1
            Number of equality-saturation iterations.

        ruleset : str or list of str, default="default"
            Which equivalence rules to use:

            - a builtin rule set name: "default", "params", "simple",
              "constant", "basic", "fun" or "merge-only";
            - "@FILE": a text file with one rule per line ("#" comments);
            - a rule string or list of rule strings (joined with ";"),
              e.g. "x + 0 -> x; log(exp(x)) <=> x".

            A rule is written as `lhs -> rhs` (one-way) or `lhs <=> rhs`
            (bidirectional), optionally with conditions on the matched
            pattern variables: "x / x -> 1 | isNotZero(x), isPositive(y)".
            Patterns use the usual expression syntax where `x<i>` is
            variable i, `t<i>` is parameter i, and single letters (or
            `v<i>`) are wildcards. `...` matches the remaining factors of a
            product (or summands of a sum) of any arity, e.g.
            `exp(v1) * ... -> recip(exp(negate(v1))) * ...` rewrites the
            `exp` factor inside any product (needed because products are
            matched as exact multisets of their factors). Known conditions: isConst, isConstPos,
            isNotParam, isNotZero, isEven, isInteger, isPositive, isValid.

            See the built-in rules at
            https://github.com/folivetti/srtree/blob/main/src/Algorithm/EqSat/Simplify.hs

        Note: if the e-graph is large, this will take some seconds. This will not ensure saturation as it will run each rule
        sequentially.
        '''
        rs = _ruleset_arg(ruleset)
        query = f"eqsat {self._dbSpec()} {self.dataset_name} {n} {rs}"
        return self.runQuery(query, df=False)
    def getNExpressions(self, eid, n=10, permutations="off", asDiv=False, asSqr=False, maxlen=0):
        ''' return up to n expressions equivalent to e-class id eid

        The expressions are enumerated by crossing the e-node alternatives of
        the e-class and its sub-classes (so rewritten equivalents show up
        here), deduplicated by their printed form.

        Parameters
        ----------

        eid : int
            E-class id

        n : int, default=10
            Maximum number of distinct expressions to return

        permutations : bool or str, default="off"
            If True or "permutations", also display the distinct orderings of
            the children of every sum and product in each expression (e.g.
            `x + 2*x + log(x)`, `2*x + x + log(x)`, `log(x) + x + 2*x`, ...),
            natural order first. If False or "off", display each expression once.

        asDiv : bool, default=False
            Render Recip factors inside products as division, paired with the
            factor before them (Mul[x, y, Recip z] renders as `x * (y / z)`,
            Mul[x, Recip z, y] as `(x / z) * y`, Mul[Recip z, x, y] as
            `(1 / z) * x * y`), so permuted orderings stay distinct.
            Consecutive Recips chain as repeated division (Mul[x, Recip z,
            Recip w] renders as `((x / z) / w)`).

        asSqr : bool, default=False
            Render squares as `SQR(x)` instead of `(x ^ 2.0)`.

        maxlen : int, default=0
            Maximum expression size (0 = no limit), counted as the number of
            nodes as written -- every variable, parameter and numeric
            constant counts one, every operator counts one, and a division
            counts as one operator (so `x0 * (t0 / (x1 ^ 2.0))` has size 7).
            Expressions larger than this are pruned while enumerating, so
            long (e.g. cycle-spliced) variants neither show up in the output
            nor consume the row budget `n`.
        '''
        opts = ["permutations" if permutations else "off"] if isinstance(permutations, bool) else [str(permutations)]
        if asDiv:
            opts.append("div")
        if asSqr:
            opts.append("sqr")
        if maxlen and maxlen > 0:
            opts.append(f"maxlen={int(maxlen)}")
        return self.runQuery(f"getNExprs {self._dbSpec()} {self.dataset_name} {n} {eid} {' '.join(opts)}")
    def subtrees(self, n):
        ''' Return the subtrees of e-class n

        Parameters
        ----------
        n : int
            E-class id of the e-class
        '''
        return self.runQuery(f"subtrees {self._dbSpec()} {self.dataset_name} {n}", df=False)
    def insert(self, expr, alg="TIR", relabel=True):
        ''' Insert a new expression

        Parameters
        ----------
        expr : str
            Expression to be inserted
        alg : str, default="TIR"
            Equation format/algorithm used to parse the expression (one of
            TIR, HL, OPERON, BINGO, GOMEA, PYSR, SBP, EPLEX, NEOGP).
        relabel : bool, default=True
            If True, parameter indices are relabeled per occurrence (so
            `t0 + t0` arrives as two distinct parameters). If False, `t<N>`
            is exactly `Param N`, no relabeling: repeated `tN` labels stay
            shared and a printed form can be re-inserted verbatim into its
            own e-class (round-trip closure).
        '''
        algArg = alg if relabel else f"{alg}-PARAMS"
        return self.runQuery(f"insert {self._dbSpec()} {self.dataset_name} {algArg} {expr}", df=False)
    def pareto(self, byFitness=True, ci=False, dataPath=None):
        ''' Return the Pareto front of accuracy x size

        Parameters
        ----------

        byFitness : bool, default=True
            Whether the first objective is fitness or description length
        ci : bool, default=False
            Whether to include profile-likelihood confidence intervals
        dataPath : str, default=None
            CSV used to compute the CIs. If None, uses self.dataset.
        '''
        cistr = " with ci" if ci else ""
        dataStr = f" data {dataPath or self.dataset}" if ci else ""
        byFitnessStr = " by fitness" if byFitness else " by dl"
        front = self.runQuery(f"pareto {self._dbSpec()} {self.dataset_name}{cistr}{dataStr}{byFitnessStr}")
        col = 'Fitness' if byFitness else 'DL'
        return front[front[col] >= front[col].cummax()]
    def extractPattern(self, eid):
        ''' Returns the patterns and counts of matches for a single expression

        Parameters
        ----------
        eid : int
            e-class id of the expression.
        '''
        return self.runQuery(f"extract-pattern {self._dbSpec()} {self.dataset_name} {eid}")

    def patternInstances(self, fname="", fitDb="", dataset="", n=0, minSize=2, maxSize=10, rootsFile="-"):
        '''Enumerate (root e-class, pattern) instances for many e-classes.

        Returns a CSV string with columns
        ``RootId,RootExpression,RootSize,Pattern,PatternSize,PatternCount``.
        Patterns are enumerated from the best expression of each root with the
        same semantics as :meth:`extractPattern`.

        Parameters
        ----------
        fname : str, default=""
            E-graph database. If empty, uses ``self.db``.
        fitDb : str, default=""
            Fit database, used only when ``n > 0`` and no roots file is given.
        dataset : str, default=""
            Dataset name for the top-N selection (default: session dataset).
        n : int, default=0
            If ``rootsFile`` is not given: ``n > 0`` selects the top-N roots by
            fitness from ``fitDb``; ``n = 0`` selects every canonical e-class.
        minSize : int, default=2
            Minimum structural pattern size (``lenPat``).
        maxSize : int, default=10
            Maximum structural pattern size. ``0`` means no maximum.
        rootsFile : str, default="-"
            File with one root e-id per line. ``"-"`` means no roots file.
        '''
        db = fname or self.db
        fd = fitDb or self.fitDb
        dbSpec = f"{db}:{fd}" if fd else db
        ds = dataset or self.dataset_name
        return self.runQuery(
            f"pattern-instances {dbSpec} {ds} {n} {minSize} {maxSize} {rootsFile}",
            df=False)
    def distributionOfTokens(self, top=-1):
        ''' Return the counts and average fitness of tokens.

        '''
        n = top if top > 0 else 10000
        query = f"distribution-tokens {self._dbSpec()} {self.dataset_name} {min(n, 10000)}"
        return self.runQuery(query)

    def patternMap(self, pattern, limit=-1):
        ''' Shows what each wildcard variable matched in pattern expressions.

        For a pattern like "v0 * v1", this returns every match with columns
        showing the expression each wildcard (v0, v1, ...) resolved to, along
        with its e-class ID.

        Parameters
        ----------
        pattern : str
            A pattern with wildcards v0, v1, ...
            E.g., "v0 * v1", "exp(v0) + v1", "(v0 + v1) * v2"

        limit : int, default=-1
            Max number of matches to return. -1 = all.

        Returns
        -------
        pd.DataFrame with columns:
            Match : int
                Match index
            Expression : str
                The full matched expression at the root
            v0 : str
                Expression that v0 matched
            v0_eid : int
                E-class ID of v0's match
            v1 : str, v1_eid : int, ...
                Same for each additional wildcard
        '''
        n = limit if limit > 0 else 10000
        query = f"pattern-map {self._dbSpec()} {self.dataset_name} {pattern} {min(n, 10000)}"
        return self.runQuery(query)

    def eclassTerminals(self, eid):
        ''' List all unique terminals (variables, parameters, constants) inside an e-class.

        Parameters
        ----------
        eid : int
            E-class id to inspect.

        Returns
        -------
        pd.DataFrame with columns:
            Type : str
                One of "Var", "Param", or "Const"
            Name : str
                The terminal name, e.g. "x0", "t1", "3.14"
        '''
        df = self.runQuery(f"eclass-terminals {self._dbSpec()} {self.dataset_name} {eid}")
        if "Name" in df.columns:
            df["Name"] = df["Name"].astype(str)
        return df

    def getENodeInfo(self, eid):
        ''' List the e-nodes inside an e-class.

        Parameters
        ----------
        eid : int
            E-class id to inspect.

        Returns
        -------
        pd.DataFrame with columns:
            Symbol : str
                String representation of the operator or terminal, e.g. "+",
                "Sin", "x0", "t1", "3.14".
            Arity : int
                Number of children of the e-node (operand occurrences for
                flattened Add/Mul nodes).
            Cost : int
                Cost of the e-node's subtree under the default cost function.
        '''
        return self.runQuery(f"getENodeInfo {self._dbSpec()} {self.dataset_name} {eid}")

    def save(self, fname):
        ''' Save the e-graph file

        Parameters
        ----------
        fname : str
            Filename
        '''
        return self.persist(fname)
    def load(self, fname):
        ''' Load an e-graph file

        Parameters
        ----------
        fname : str
            Filename
        '''
        return self.loadDB(fname)
    def persist(self, fname="", fitDb=""):
        ''' Save the current e-graph to the SQLite database file fname
        (srtree-db). A later top/distribution/count/pareto on the
        same file runs the query directly in SQLite.

        Parameters
        ----------
        fname : str, default=""
            SQLite database filename. If empty, uses self.db.
        fitDb : str, default=""
            Optional separate fit database filename. If provided, the command
            string embeds it as `fname:fit_path`. If empty, uses fname for both.
        '''
        db = fname or self.db
        fd = fitDb or self.fitDb
        dbSpec = f"{db}:{fd}" if fd else db
        return self.runQuery(f"persist {dbSpec} {self.dataset_name}", df=False)
    def loadDB(self, fname="", fitDb=""):
        ''' Load an e-graph previously persisted with `persist` into memory.

        Parameters
        ----------
        fname : str, default=""
            SQLite database filename. If empty, uses self.db.
        fitDb : str, default=""
            Optional separate fit database filename. If provided, the command
            string embeds it as `fname:fit_path`. If empty, uses fname for both.
        '''
        db = fname or self.db
        fd = fitDb or self.fitDb
        dbSpec = f"{db}:{fd}" if fd else db
        return self.runQuery(f"load {dbSpec} {self.dataset_name}", df=False)
    def importDB(self, eqs, fname="", extractParameters=True, fitDb=""):
        ''' Build an e-graph directly in the SQLite database `fname`,
        out-of-core, by streaming the expressions in the CSV file `eqs` into
        the database (structural, content-addressed, bounded memory) -- no
        in-memory e-graph is built first. The resulting database is identical
        to `persist` of the corresponding in-memory seed and can be saturated
        with `dbEqSat`.

        IMPORTANT: the extension of the CSV file must match the source
        algorithm (e.g. `.tir`), as with `importFromCSV`.

        Parameters
        ----------
        eqs : str
            Path to the CSV file of expressions.
        fname : str, default=""
            SQLite database filename to build. If empty, uses self.db.
        extractParameters : bool, default=True
            Whether to extract parameter values from the expressions.
        fitDb : str, default=""
            Optional separate fit database filename.
        '''
        db = fname or self.db
        fd = fitDb or self.fitDb
        dbSpec = f"{db}:{fd}" if fd else db
        return self.runQuery(f"import {dbSpec} {eqs} {self.dataset_name}", df=False)
    def dbStream(self, fname="", op="", budget=1000, fitDb=""):
        ''' PoC: stream the enode table by operator through a SQLite cursor and
        report the total count of matching nodes and the first `budget` matched
        e-classes, to validate O(1)-memory streaming matching.
        '''
        db = fname or self.db
        fd = fitDb or self.fitDb
        dbSpec = f"{db}:{fd}" if fd else db
        return self.runQuery(f"stream {dbSpec} {op} {budget}", df=False)
    def dbPushFit(self, fname="", fitDb=""):
        ''' Write the current e-graph's fitness/DL metrics into the @fit@ table
        of the SQLite database fname (the graph structure is left intact).

        Parameters
        ----------
        fname : str, default=""
            SQLite database filename. If empty, uses self.db.
        fitDb : str, default=""
            Optional separate fit database filename.
        '''
        db = fname or self.db
        fd = fitDb or self.fitDb
        dbSpec = f"{db}:{fd}" if fd else db
        return self.runQuery(f"push-fit {dbSpec} {self.dataset_name}", df=False)
    def dbRefreshFitness(self, fname="", fitDb=""):
        ''' Overwrite the in-memory fitness values with those stored in the
        @fit@ table of the SQLite database fname (per e-class, by canonical
        id).

        Parameters
        ----------
        fname : str, default=""
            SQLite database filename. If empty, uses self.db.
        fitDb : str, default=""
            Optional separate fit database filename.
        '''
        db = fname or self.db
        fd = fitDb or self.fitDb
        dbSpec = f"{db}:{fd}" if fd else db
        return self.runQuery(f"refresh-fitness {dbSpec} {self.dataset_name}", df=False)
    def dbEqSat(self, fname="", iterations=10, ruleset="default", fitDb=""):
        ''' Run equality saturation fully out-of-core against the e-graph
        stored in `fname`: the graph is lazily loaded from the DB, saturated,
        and written back. O(1) memory (paged). See `eqsat` for the `ruleset`
        syntax (builtin name, "@FILE", or inline rules separated by ";").

        Parameters
        ----------

        fname : str, default=""
            SQLite database filename. If empty, uses self.db.

        iterations : int, default=10
            Number of equality-saturation iterations.

        ruleset : str or list of str, default="default"
            Rule set specification (see `eqsat`).

        fitDb : str, default=""
            Optional separate fit database filename.
        '''
        db = fname or self.db
        fd = fitDb or self.fitDb
        dbSpec = f"{db}:{fd}" if fd else db
        rs = _ruleset_arg(ruleset)
        return self.runQuery(f"eqsat {dbSpec} {self.dataset_name} {iterations} {rs}", df=False)
    def dbEqSatFrontier(self, fname="", iterations=10, ruleset="default", fitDb=""):
        ''' Re-saturate only the frontier of a lazily loaded (out-of-core) e-graph:
        the e-classes that were created or merged since the last re-saturation pass
        (tracked in the DB's `frontier` table). The matcher's candidate roots are
        restricted to the frontier, so unchanged parts of the graph are not re-worked.
        The frontier is cleared afterwards. O(1) memory (paged). The pure in-memory
        eggp loop and a full `dbEqSat` are unaffected. See `eqsat` for the
        `ruleset` syntax (builtin name, "@FILE", or inline rules separated by ";").
        '''
        db = fname or self.db
        fd = fitDb or self.fitDb
        dbSpec = f"{db}:{fd}" if fd else db
        rs = _ruleset_arg(ruleset)
        return self.runQuery(f"eqsat-frontier {dbSpec} {self.dataset_name} {iterations} {rs}", df=False)
    def dbInsert(self, fname="", expr="", alg="TIR", fitDb="", relabel=True):
        ''' Local eggp delta: insert a single expression into the DB-backed
        (out-of-core) e-graph in `fname`. Its subgraph is written through and
        content-addressed (existing subexpressions dedup against the live
        tables); every genuinely-new class is marked as part of the
        re-saturation frontier, so a later `dbEqSatFrontier` re-saturates only
        what changed. Returns the root e-class id (as an int), symmetric with
        the in-memory `insert`. O(subgraph) work, O(1) memory.

        Parameters
        ----------
        fname : str, default=""
            SQLite database filename. If empty, uses self.db.
        expr : str
            Expression to insert
        fitDb : str, default=""
            Optional separate fit database filename.
        relabel : bool, default=True
            If True, parameter indices are relabeled per occurrence (so
            `t0 + t0` arrives as two distinct parameters). If False, `t<N>`
            is exactly `Param N`, no relabeling: repeated `tN` labels stay
            shared and a printed form can be re-inserted verbatim into its
            own e-class (round-trip closure).

        Returns
        -------
        int : the root e-class id
        '''
        db = fname or self.db
        fd = fitDb or self.fitDb
        dbSpec = f"{db}:{fd}" if fd else db
        algArg = alg if relabel else f"{alg}-PARAMS"
        v = self.runQuery(f"insert {dbSpec} {self.dataset_name} {algArg} {expr}", df=False)
        return int(str(v).strip())
    def dbSetFit(self, fname="", eid=0, fitness=0.0, fitDb=""):
        ''' Record the fitness of a single e-class in `dataset_fit`, so a
        newly-inserted DB expression (from `dbInsert`) can be ranked by the query
        layer once the eggp loop has evaluated it.
        '''
        db = fname or self.db
        fd = fitDb or self.fitDb
        dbSpec = f"{db}:{fd}" if fd else db
        return self.runQuery(f"set-fit {dbSpec} {self.dataset_name} {eid} {fitness}", df=False)
    def importFromCSV(self, fname, extractParameters=True):
        ''' import equations from a CSV file
        IMPORTANT: the extension of the CSV file must match the source
        algorithm used to generate the equations: tir, itea, operon, pysr, bingo, eplex, feat, gomea.
        The format of the file should be a comma separated list of equation,parameters,fitness

        Parameters
        ----------
        fname : str
            Filename
        extractParameters : bool
            whether to convert floating points in the expression to parameters
        '''
        return self.importDB(fname, self.db, extractParameters)

    _PROFILE_ERR_PREFIXES = ("theta has fewer", "theta/parameter mismatch", "extraction failed",
                             "The id", "profiling failed", "prediction failed",
                             "MLE optimization failed", "Bates profiling failed",
                             "no theta stored", "expression has no parameters",
                             "expression parameters are not contiguous")

    def _profileDataRaw(self, eid, dataPath=None, dataSpec=None):
        ''' Run the Haskell ``profile-data`` command and return its raw
        (profiles + contours) response. Raises ValueError on an error. '''
        data = dataSpec or dataPath or self.dataset
        raw = self.runQuery(
            f"profile-data {self._dbSpec()} {self.dataset_name} {eid} {data}",
            df=False
        )
        if not raw or raw.strip().startswith(self._PROFILE_ERR_PREFIXES):
            raise ValueError(raw.strip() if raw else "Empty response from profile-data")
        return raw

    def _predictionDataRaw(self, eid, dataPath=None, dataSpec=None):
        ''' Run the Haskell ``prediction-data`` command and return its raw
        (prediction-interval) response. Raises ValueError on an error. '''
        data = dataSpec or dataPath or self.dataset
        raw = self.runQuery(
            f"prediction-data {self._dbSpec()} {self.dataset_name} {eid} {data}",
            df=False
        )
        if not raw or raw.strip().startswith(self._PROFILE_ERR_PREFIXES):
            raise ValueError(raw.strip() if raw else "Empty response from prediction-data")
        return raw

    @staticmethod
    def _profileSection(raw, header):
        ''' Return the blank-line-separated section starting with `header`. '''
        for sec in raw.strip().split("\n\n"):
            if sec.lstrip().startswith(header):
                return sec
        return ""

    @staticmethod
    def _parsePrediction(section):
        ''' Parse the prediction-interval section:
        ``method,<profile|laplace>`` then ``x0,yhat,lower,upper`` rows.
        Returns None when the section is absent/malformed (e.g. a
        multi-variable model, for which no prediction band is produced). '''
        lines = [l for l in section.strip().split("\n") if l.strip()]
        if not lines or not lines[0].startswith("method,"):
            return None
        method = lines[0].split(",", 1)[1].strip()
        rows = []
        for line in lines[1:]:
            if line.startswith("x0,"):
                continue
            parts = line.split(",")
            if len(parts) != 4:
                continue
            try:
                rows.append([float(p) for p in parts])
            except ValueError:
                continue
        if not rows:
            return None
        arr = np.asarray(rows, dtype=float)
        return {"method": method, "x0": arr[:, 0], "yhat": arr[:, 1],
                "lower": arr[:, 2], "upper": arr[:, 3]}

    def profilePlot(self, eid, dataPath=None, dataSpec=None, saveTo=None):
        ''' Compute profile-likelihood data and plot tau vs theta curves and
        pairwise theta x theta contour plots.

        Use :meth:`predictionPlot` for the prediction interval.

        Parameters
        ----------
        eid : int
            The e-class ID of the expression to profile.

        dataPath : str, default=None
            Path to the dataset CSV. If None, uses self.dataset.

        dataSpec : str, default=None
            Full data spec for loadDataset (e.g. "file.csv:::y:0,1").
            If provided, overrides dataPath. The spec format is:
            file:start:end:target:features:yerr

        saveTo : str, default=None
            If provided, save the plot to this file path instead of showing.

        Returns
        -------
        fig : matplotlib Figure
        '''
        import matplotlib
        if saveTo:
            matplotlib.use('Agg')
        import matplotlib.pyplot as plt
        from matplotlib.colors import Normalize
        from matplotlib.cm import ScalarMappable

        raw = self._profileDataRaw(eid, dataPath, dataSpec)

        # Select sections by header so a missing section does not shift the
        # profile/contour parsing.
        profile_section = self._profileSection(raw, "param,")
        contour_section = self._profileSection(raw, "i,j,")

        # Parse profile data
        profile_lines = [l for l in profile_section.strip().split("\n") if l and not l.startswith("param,")]
        profiles = {}  # param_idx -> (taus, thetas_per_param, opt)
        for line in profile_lines:
            parts = line.split(",")
            param_idx = int(parts[0])
            tau = float(parts[1])
            thetas = [float(x) for x in parts[2:-1]]
            opt = float(parts[-1])
            if param_idx not in profiles:
                profiles[param_idx] = {"taus": [], "thetas": [[] for _ in range(len(thetas))], "opt": opt}
            profiles[param_idx]["taus"].append(tau)
            for c, v in enumerate(thetas):
                profiles[param_idx]["thetas"][c].append(v)

        # Parse contour data
        contour_lines = [l for l in contour_section.strip().split("\n") if l and not l.startswith("i,j,")]
        contours = {}  # (i,j) -> (theta_i, theta_j)
        for line in contour_lines:
            parts = line.split(",")
            i, j = int(parts[0]), int(parts[1])
            ti, tj = float(parts[2]), float(parts[3])
            if (i, j) not in contours:
                contours[(i, j)] = ([], [])
            contours[(i, j)][0].append(ti)
            contours[(i, j)][1].append(tj)

        k = len(profiles)
        if k == 0:
            raise ValueError("No profile data returned. Check that the expression has parameters.")

        # Layout: the tau-vs-theta profiles first (wrapping into rows when there
        # are many), then one panel per (theta_i, theta_j) pair so contours
        # never overlap. `ncols` caps the figure width for high-dimensional fits.
        n_contour_pairs = k * (k - 1) // 2
        ncols = max(1, min(k, 4))
        nrows_prof = (k + ncols - 1) // ncols
        nrows_cont = (n_contour_pairs + ncols - 1) // ncols if n_contour_pairs else 0
        nrows = nrows_prof + nrows_cont
        fig = plt.figure(figsize=(5 * ncols, 4 * nrows))
        gs = fig.add_gridspec(nrows, ncols, hspace=0.45, wspace=0.35,
                              top=0.95, bottom=0.06, left=0.07, right=0.98)

        # Plot theta vs tau for each parameter (theta on x, tau on y)
        for p_idx in range(k):
            ax = fig.add_subplot(gs[p_idx // ncols, p_idx % ncols])
            prof = profiles[p_idx]
            taus = np.array(prof["taus"])
            thetas_p = np.array(prof["thetas"][p_idx])  # the profiled parameter
            opt_val = prof["opt"]

            # Sort by tau for clean plotting
            order = np.argsort(taus)
            ax.plot(thetas_p[order], taus[order], 'b-', linewidth=1.5, label=f'theta_{p_idx}')
            ax.axvline(x=opt_val, color='r', linestyle='--', alpha=0.5, label=f'MLE={opt_val:.4g}')
            ax.axhline(y=0, color='gray', linestyle=':', alpha=0.5)
            ax.set_xlabel(f'theta_{p_idx}')
            ax.set_ylabel('tau')
            ax.set_title(f'Profile: theta_{p_idx}')
            ax.legend(fontsize=8)
            ax.grid(True, alpha=0.3)

        # One subplot per pairwise contour
        for idx, (i, j) in enumerate((i, j) for i in range(k) for j in range(i + 1, k)):
            ax = fig.add_subplot(gs[nrows_prof + idx // ncols, idx % ncols])
            if (i, j) in contours:
                ti_arr = np.array(contours[(i, j)][0])
                tj_arr = np.array(contours[(i, j)][1])
                ax.plot(ti_arr, tj_arr, 'b-', linewidth=1.5)
                ax.plot(profiles[i]["opt"], profiles[j]["opt"], 'r+', markersize=10,
                        markeredgewidth=2, label='MLE')
                ax.legend(fontsize=8)
            ax.set_xlabel(f'theta_{i}')
            ax.set_ylabel(f'theta_{j}')
            ax.set_title(f'Contour: theta_{i} x theta_{j}')
            ax.grid(True, alpha=0.3)
            ax.set_box_aspect(1)

        if saveTo:
            fig.savefig(saveTo, dpi=150, bbox_inches='tight')
        return fig

    def predictionPlot(self, eid, dataPath=None, dataSpec=None, saveTo=None):
        ''' Plot the profile-likelihood 95% prediction interval.

        x0 is varied over its observed range. For multi-variable models the
        other variables are held at their training mean (a 1-D slice of the
        model). The band is the profile-likelihood interval with a Laplace
        fallback; the method used is attached as ``fig.profile_method`` and
        the parsed data as ``fig.prediction``.

        Parameters
        ----------
        eid : int
            The e-class ID of the expression.

        dataPath : str, default=None
            Path to the dataset CSV. If None, uses self.dataset.

        dataSpec : str, default=None
            Full data spec for loadDataset; overrides dataPath.

        saveTo : str, default=None
            If provided, save the plot to this file path instead of showing.

        Returns
        -------
        fig : matplotlib Figure
        '''
        import matplotlib
        if saveTo:
            matplotlib.use('Agg')
        import matplotlib.pyplot as plt

        raw = self._predictionDataRaw(eid, dataPath, dataSpec)
        pred = self._parsePrediction(raw)
        if pred is None:
            raise ValueError("no prediction interval available for this expression")

        fig, ax = plt.subplots(figsize=(8, 4.5))
        ax.fill_between(pred["x0"], pred["lower"], pred["upper"],
                        alpha=0.25, color="C0", label="95% prediction interval")
        ax.plot(pred["x0"], pred["yhat"], color="C0", label="prediction")
        ax.set_xlabel("x0")
        ax.set_ylabel("y")
        ax.set_title("Prediction (profile-likelihood)" if pred["method"] == "profile"
                     else "Prediction (Laplace fallback)")
        ax.legend(fontsize=8)
        ax.grid(True, alpha=0.3)
        fig.prediction = pred
        fig.profile_method = pred["method"]

        if saveTo:
            fig.savefig(saveTo, dpi=150, bbox_inches="tight")
        return fig

    def predictionData(self, eid, dataPath=None, dataSpec=None):
        ''' Return the profile-likelihood 95% prediction interval computed by
        ``profile-data`` as a DataFrame with columns ``x0, yhat, lower, upper``.

        x0 is varied over its observed range and, for multi-variable models,
        the other variables are held at their training mean. If no prediction
        band is available (e.g. a parameter-free expression) an empty DataFrame
        is returned with ``df.attrs["method"]`` = None; otherwise the method is
        ``"profile"`` or ``"laplace"`` (the latter when the profile walk fell
        back to the Laplace approximation).
        '''
        raw = self._predictionDataRaw(eid, dataPath, dataSpec)
        pred = self._parsePrediction(raw)
        cols = ["x0", "yhat", "lower", "upper"]
        if pred is None:
            df = pd.DataFrame(columns=cols)
            df.attrs["method"] = None
            return df
        df = pd.DataFrame({"x0": pred["x0"], "yhat": pred["yhat"],
                           "lower": pred["lower"], "upper": pred["upper"]})
        df.attrs["method"] = pred["method"]
        return df

    def getNEclasses(self, eid, n=10):
        return self.runQuery(f"getNEclasses {self._dbSpec()} {self.dataset_name} {n} {eid}")
