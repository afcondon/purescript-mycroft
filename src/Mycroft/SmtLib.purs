-- | The typed veneer: untyped `Term`s built by smart constructors,
-- | simple-smt style. Enough SMTLib2 for finite-domain work — enum
-- | sorts, Int arithmetic for cardinality, uninterpreted functions,
-- | named assertions, models, unsat cores — and for optimisation:
-- | objectives, soft assertions, and checks under assumptions.
-- |
-- | Every command the veneer speaks is first a pure `Command` value,
-- | so a whole script can be built, inspected and printed (`printScript`)
-- | without a solver; the effectful functions (`assert`, `checkSat`, …)
-- | send that same value through the session and decode its response.
module Mycroft.SmtLib
  ( Sort(..)
  , Term(..)
  , Result(..)
  , Model
  , Command(..)
  , ObjectivePriority(..)
  , Objective
  , commandSExpr
  , printCommand
  , printScript
  , runCommand
  , runScript
  , setOption
  , produceModels
  , produceUnsatCores
  , produceUnsatAssumptions
  , setObjectivePriority
  , setTimeLimit
  , declareEnum
  , declareConst
  , declareFun
  , assert
  , assertNamed
  , assertSoft
  , minimize
  , maximize
  , checkSat
  , checkSatAssuming
  , getModel
  , getValue
  , getUnsatCore
  , getUnsatAssumptions
  , getObjectives
  , getInfo
  , getReasonUnknown
  , getStatistics
  , push
  , pop
  , inNewScope
  , tBool
  , tInt
  , var
  , app
  , eqT
  , neqT
  , distinct
  , andT
  , orT
  , notT
  , implies
  , ite
  , boolLit
  , intLit
  , addT
  , subT
  , negT
  , mulT
  , divT
  , modT
  , leT
  , ltT
  , geT
  , gtT
  , countEq
  , lookupAtom
  , lookupInt
  , readInt
  ) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Data.String as String
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff, Milliseconds(..), finally)
import Effect.Exception (error)
import Mycroft.SExpr (SExpr(..))
import Mycroft.SExpr as SExpr
import Mycroft.Solver (Solver, ackCommand, command)

newtype Sort = Sort SExpr

derive instance Eq Sort

instance Show Sort where
  show (Sort s) = "(Sort " <> show s <> ")"

newtype Term = Term SExpr

derive instance Eq Term

instance Show Term where
  show (Term t) = "(Term " <> show t <> ")"

data Result = Sat | Unsat | Unknown

derive instance Eq Result

instance Show Result where
  show = case _ of
    Sat -> "Sat"
    Unsat -> "Unsat"
    Unknown -> "Unknown"

-- | Constant assignments from `get-model`: name ↦ value s-expression.
type Model = Map String SExpr

-- ---------------------------------------------------------------------------
-- Commands as values
-- ---------------------------------------------------------------------------

-- | The SMTLib2 commands Mycroft speaks, as data. `commandSExpr` is the
-- | one place each is given its wire form; the effectful veneer below
-- | sends these values, and `printScript` writes them to a file.
data Command
  = SetOption String String
  | DeclareEnum { name :: String, ctors :: Array String }
  | DeclareConst String Sort
  | DeclareFun String (Array Sort) Sort
  | Assert Term
  | AssertNamed String Term
  | AssertSoft { weight :: Int, group :: Maybe String } Term
  | Minimize Term
  | Maximize Term
  | CheckSat
  | CheckSatAssuming (Array Term)
  | GetModel
  | GetValue (Array Term)
  | GetUnsatCore
  | GetUnsatAssumptions
  | GetObjectives
  | GetInfo String
  | Push
  | Pop

derive instance Eq Command

-- | How several objectives combine (z3's `:opt.priority`):
-- | lexicographically in the order they were added (z3's default), as
-- | a Pareto front, or each optimised independently.
data ObjectivePriority = Lexicographic | Pareto | Box

derive instance Eq ObjectivePriority

instance Show ObjectivePriority where
  show = case _ of
    Lexicographic -> "Lexicographic"
    Pareto -> "Pareto"
    Box -> "Box"

-- | One line of `get-objectives`: the objective as the solver prints it
-- | and its value at the optimum. Objectives come back in the order
-- | they were added. A soft-assertion group appears as its group name
-- | (`var group`), and the ungrouped soft assertions as `var ""`; its
-- | value is the total weight of the soft assertions left unsatisfied.
-- | An unbounded objective's value is not a numeral (z3 writes `oo`,
-- | `(* (- 1) oo)`, or a sum with `epsilon`), so `readInt` gives
-- | `Nothing` for it.
type Objective = { objective :: Term, value :: SExpr }

-- | The wire form of a command.
commandSExpr :: Command -> SExpr
commandSExpr = case _ of
  SetOption key value -> List [ Atom "set-option", Atom key, Atom value ]
  DeclareEnum { name, ctors } ->
    List
      [ Atom "declare-datatypes"
      , List [ List [ Atom name, Atom "0" ] ]
      , List [ List (map (\c -> List [ Atom c ]) ctors) ]
      ]
  DeclareConst name (Sort sort) -> List [ Atom "declare-const", Atom name, sort ]
  DeclareFun name args (Sort ret) ->
    List [ Atom "declare-fun", Atom name, List (map (\(Sort a) -> a) args), ret ]
  Assert (Term t) -> List [ Atom "assert", t ]
  AssertNamed name (Term t) ->
    List [ Atom "assert", List [ Atom "!", t, Atom ":named", Atom name ] ]
  AssertSoft { weight, group } (Term t) ->
    List
      ( [ Atom "assert-soft", t, Atom ":weight", Atom (show weight) ]
          <> case group of
            Just g -> [ Atom ":id", Atom g ]
            Nothing -> []
      )
  Minimize (Term t) -> List [ Atom "minimize", t ]
  Maximize (Term t) -> List [ Atom "maximize", t ]
  CheckSat -> List [ Atom "check-sat" ]
  CheckSatAssuming literals -> List [ Atom "check-sat-assuming", List (map termSExpr literals) ]
  GetModel -> List [ Atom "get-model" ]
  GetValue terms -> List [ Atom "get-value", List (map termSExpr terms) ]
  GetUnsatCore -> List [ Atom "get-unsat-core" ]
  GetUnsatAssumptions -> List [ Atom "get-unsat-assumptions" ]
  GetObjectives -> List [ Atom "get-objectives" ]
  GetInfo key -> List [ Atom "get-info", Atom key ]
  Push -> List [ Atom "push", Atom "1" ]
  Pop -> List [ Atom "pop", Atom "1" ]

printCommand :: Command -> String
printCommand = SExpr.print <<< commandSExpr

-- | A script as SMTLib2 text, one command to a line — what
-- | `z3 file.smt2` reads. Pure: no solver is involved.
printScript :: Array Command -> String
printScript commands = joinWith "" (map (\c -> printCommand c <> "\n") commands)

-- | Send one command and return the solver's response undecoded. The
-- | typed functions below are the decoded path; this is the escape
-- | hatch for a response Mycroft does not read.
runCommand :: Solver -> Command -> Aff SExpr
runCommand s = command s <<< commandSExpr

-- | Send a script of commands each answered by `success` —
-- | declarations, assertions, options, objectives, scopes — in
-- | lockstep. A question (`CheckSat`, `GetModel`, …) in the script is
-- | an error here: ask those with the typed functions.
runScript :: Solver -> Array Command -> Aff Unit
runScript s = Array.foldM (\_ c -> acknowledge s c) unit

acknowledge :: Solver -> Command -> Aff Unit
acknowledge s = ackCommand s <<< commandSExpr

termSExpr :: Term -> SExpr
termSExpr (Term t) = t

-- ---------------------------------------------------------------------------
-- Options
-- ---------------------------------------------------------------------------

setOption :: Solver -> String -> String -> Aff Unit
setOption s k v = acknowledge s (SetOption k v)

produceModels :: Solver -> Aff Unit
produceModels s = setOption s ":produce-models" "true"

produceUnsatCores :: Solver -> Aff Unit
produceUnsatCores s = setOption s ":produce-unsat-cores" "true"

-- | Needed before `getUnsatAssumptions`.
produceUnsatAssumptions :: Solver -> Aff Unit
produceUnsatAssumptions s = setOption s ":produce-unsat-assumptions" "true"

setObjectivePriority :: Solver -> ObjectivePriority -> Aff Unit
setObjectivePriority s priority = setOption s ":opt.priority" case priority of
  Lexicographic -> "lex"
  Pareto -> "pareto"
  Box -> "box"

-- | Bound each later check (z3's `:timeout`). A check that runs out
-- | answers `Unknown`, and `getReasonUnknown` then says `"timeout"`.
setTimeLimit :: Solver -> Milliseconds -> Aff Unit
setTimeLimit s (Milliseconds ms) = setOption s ":timeout" (show (Int.round ms))

-- ---------------------------------------------------------------------------
-- Declarations and assertions
-- ---------------------------------------------------------------------------

-- | (declare-datatypes ((Name 0)) (((c1) (c2) …))) — a nullary
-- | datatype, i.e. an enumeration.
declareEnum :: Solver -> { name :: String, ctors :: Array String } -> Aff Sort
declareEnum s enum = do
  acknowledge s (DeclareEnum enum)
  pure (Sort (Atom enum.name))

declareConst :: Solver -> String -> Sort -> Aff Term
declareConst s name sort = do
  acknowledge s (DeclareConst name sort)
  pure (Term (Atom name))

declareFun :: Solver -> String -> Array Sort -> Sort -> Aff Term
declareFun s name args ret = do
  acknowledge s (DeclareFun name args ret)
  pure (Term (Atom name))

assert :: Solver -> Term -> Aff Unit
assert s t = acknowledge s (Assert t)

-- | (assert (! t :named n)) — named assertions are what unsat cores
-- | are made of.
assertNamed :: Solver -> String -> Term -> Aff Unit
assertNamed s n t = acknowledge s (AssertNamed n t)

-- | (assert-soft t :weight w :id g) — an assertion the optimiser may
-- | drop, at a cost of its weight. Soft assertions sharing a group are
-- | one objective, minimising the total weight dropped; groups are
-- | objectives alongside `minimize`/`maximize`, ordered by first use.
assertSoft :: Solver -> { weight :: Int, group :: Maybe String } -> Term -> Aff Unit
assertSoft s options t = acknowledge s (AssertSoft options t)

-- ---------------------------------------------------------------------------
-- Objectives
-- ---------------------------------------------------------------------------

-- | Add an objective. With several, the first added is optimised first
-- | (lexicographic, z3's default; see `setObjectivePriority`). Once
-- | there are objectives, `checkSat` optimises.
minimize :: Solver -> Term -> Aff Unit
minimize s t = acknowledge s (Minimize t)

maximize :: Solver -> Term -> Aff Unit
maximize s t = acknowledge s (Maximize t)

-- | The objectives' values at the optimum the last `checkSat` found.
getObjectives :: Solver -> Aff (Array Objective)
getObjectives s = do
  r <- runCommand s GetObjectives
  let
    unexpected :: forall a. Aff a
    unexpected = throwError (error ("get-objectives: unexpected response: " <> SExpr.print r))
  case r of
    List items -> case Array.uncons items of
      Just { head: Atom "objectives", tail } -> for tail case _ of
        List [ objective, value ] -> pure { objective: Term objective, value }
        -- the ungrouped soft assertions: z3 prints an empty name
        List [ value ] -> pure { objective: Term (Atom ""), value }
        _ -> unexpected
      _ -> unexpected
    _ -> unexpected

-- ---------------------------------------------------------------------------
-- Checking
-- ---------------------------------------------------------------------------

checkSat :: Solver -> Aff Result
checkSat s = runCommand s CheckSat >>= decodeResult "check-sat"

-- | Check with the given Bool literals (constants or their negations)
-- | assumed true for this check only — nothing is asserted, so nothing
-- | needs popping. If unsat, `getUnsatAssumptions` names which of them
-- | were to blame.
checkSatAssuming :: Solver -> Array Term -> Aff Result
checkSatAssuming s literals =
  runCommand s (CheckSatAssuming literals) >>= decodeResult "check-sat-assuming"

decodeResult :: String -> SExpr -> Aff Result
decodeResult name = case _ of
  Atom "sat" -> pure Sat
  Atom "unsat" -> pure Unsat
  Atom "unknown" -> pure Unknown
  other -> throwError (error (name <> ": unexpected response: " <> SExpr.print other))

-- ---------------------------------------------------------------------------
-- Reading answers
-- ---------------------------------------------------------------------------

getModel :: Solver -> Aff Model
getModel s = do
  r <- runCommand s GetModel
  case parseModel r of
    Right m -> pure m
    Left err -> throwError (error ("get-model: " <> err <> " in: " <> SExpr.print r))

parseModel :: SExpr -> Either String Model
parseModel = case _ of
  List items ->
    -- older z3 wraps the list in a `model` keyword; newer doesn't
    let
      defs = case Array.uncons items of
        Just { head: Atom "model", tail } -> tail
        _ -> items
    in
      Right (Map.fromFoldable (Array.mapMaybe constDef defs))
  _ -> Left "expected a list"
  where
  constDef = case _ of
    List [ Atom "define-fun", Atom name, List [], _sort, value ] -> Just (Tuple name value)
    _ -> Nothing

-- | The values of chosen terms in the current model — any terms, not
-- | only constants — each paired with the term asked about.
getValue :: Solver -> Array Term -> Aff (Array (Tuple Term SExpr))
getValue s = case _ of
  -- z3 rejects an empty get-value; there is nothing to ask
  [] -> pure []
  terms -> do
    r <- runCommand s (GetValue terms)
    let
      unexpected :: forall a. Aff a
      unexpected = throwError (error ("get-value: unexpected response: " <> SExpr.print r))
    case r of
      List pairs | Array.length pairs == Array.length terms ->
        for (Array.zip terms pairs) case _ of
          Tuple t (List [ _, value ]) -> pure (Tuple t value)
          _ -> unexpected
      _ -> unexpected

getUnsatCore :: Solver -> Aff (Array String)
getUnsatCore s = do
  r <- runCommand s GetUnsatCore
  case r of
    List names -> for names case _ of
      Atom n -> pure n
      other -> throwError (error ("get-unsat-core: unexpected " <> SExpr.print other))
    other -> throwError (error ("get-unsat-core: unexpected response: " <> SExpr.print other))

-- | After an unsat `checkSatAssuming`: the assumptions to blame, a
-- | subset of those passed, as the solver prints them. Needs
-- | `produceUnsatAssumptions`.
getUnsatAssumptions :: Solver -> Aff (Array Term)
getUnsatAssumptions s = do
  r <- runCommand s GetUnsatAssumptions
  case r of
    List literals -> pure (map Term literals)
    other -> throwError (error ("get-unsat-assumptions: unexpected response: " <> SExpr.print other))

-- | (get-info key) — the response undecoded, e.g. `getInfo s ":version"`.
getInfo :: Solver -> String -> Aff SExpr
getInfo s key = runCommand s (GetInfo key)

-- | Why the last check answered `Unknown` (`"timeout"`, `"canceled"`,
-- | `"incomplete"`, …).
getReasonUnknown :: Solver -> Aff String
getReasonUnknown s = do
  r <- getInfo s ":reason-unknown"
  case r of
    List [ Atom ":reason-unknown", Atom reason ] -> pure (unquote reason)
    other -> throwError (error ("get-info :reason-unknown: unexpected response: " <> SExpr.print other))
  where
  -- an SMTLib2 string literal: quoted, with "" for a quote inside
  unquote text =
    let
      inner = case String.stripPrefix (String.Pattern "\"") text >>= String.stripSuffix (String.Pattern "\"") of
        Just body -> body
        Nothing -> text
    in
      String.replaceAll (String.Pattern "\"\"") (String.Replacement "\"") inner

-- | The solver's statistics for the session so far (z3's
-- | `:all-statistics`), keyed without the leading colon: `"time"`,
-- | `"memory"`, `"rlimit-count"`, ….
getStatistics :: Solver -> Aff (Map String SExpr)
getStatistics s = do
  r <- getInfo s ":all-statistics"
  case r of
    List items -> case pairs items of
      Just entries -> pure (Map.fromFoldable entries)
      Nothing -> throwError (error ("get-info :all-statistics: unexpected response: " <> SExpr.print r))
    other -> throwError (error ("get-info :all-statistics: unexpected response: " <> SExpr.print other))
  where
  pairs items = case Array.uncons items of
    Nothing -> Just []
    Just { head: Atom key, tail } -> case Array.uncons tail of
      Just { head: value, tail: rest } -> do
        name <- String.stripPrefix (String.Pattern ":") key
        more <- pairs rest
        pure (Array.cons (Tuple name value) more)
      Nothing -> Nothing
    Just _ -> Nothing

-- ---------------------------------------------------------------------------
-- Scopes
-- ---------------------------------------------------------------------------

push :: Solver -> Aff Unit
push s = acknowledge s Push

pop :: Solver -> Aff Unit
pop s = acknowledge s Pop

-- | Run an action inside a push/pop scope; the pop happens even if
-- | the action throws.
inNewScope :: forall a. Solver -> Aff a -> Aff a
inNewScope s act = push s *> finally (pop s) act

-- ---------------------------------------------------------------------------
-- Terms
-- ---------------------------------------------------------------------------

tBool :: Sort
tBool = Sort (Atom "Bool")

tInt :: Sort
tInt = Sort (Atom "Int")

var :: String -> Term
var = Term <<< Atom

app :: String -> Array Term -> Term
app f args = Term (List ([ Atom f ] <> map termSExpr args))

eqT :: Term -> Term -> Term
eqT a b = app "=" [ a, b ]

neqT :: Term -> Term -> Term
neqT a b = notT (eqT a b)

-- | Pairwise distinct. Fewer than two terms are trivially distinct.
distinct :: Array Term -> Term
distinct = case _ of
  [] -> boolLit true
  ts -> app "distinct" ts

-- | Conjunction; the empty conjunction is `true`.
andT :: Array Term -> Term
andT = case _ of
  [] -> boolLit true
  ts -> app "and" ts

-- | Disjunction; the empty disjunction is `false`.
orT :: Array Term -> Term
orT = case _ of
  [] -> boolLit false
  ts -> app "or" ts

notT :: Term -> Term
notT a = app "not" [ a ]

implies :: Term -> Term -> Term
implies a b = app "=>" [ a, b ]

ite :: Term -> Term -> Term -> Term
ite c t e = app "ite" [ c, t, e ]

boolLit :: Boolean -> Term
boolLit b = Term (Atom (if b then "true" else "false"))

intLit :: Int -> Term
intLit n =
  -- the digits of a negative are its `show` without the sign: negating
  -- first would overflow at the least Int
  if n < 0 then negT (Term (Atom (String.drop 1 (show n)))) else Term (Atom (show n))

-- | Sum; the empty sum is `0`.
addT :: Array Term -> Term
addT = case _ of
  [] -> intLit 0
  ts -> app "+" ts

subT :: Term -> Term -> Term
subT a b = app "-" [ a, b ]

-- | Arithmetic negation, (- a).
negT :: Term -> Term
negT a = app "-" [ a ]

-- | Product; the empty product is `1`.
mulT :: Array Term -> Term
mulT = case _ of
  [] -> intLit 1
  ts -> app "*" ts

-- | Integer division and remainder, SMTLib2's `div` and `mod`
-- | (Euclidean: the remainder is never negative).
divT :: Term -> Term -> Term
divT a b = app "div" [ a, b ]

modT :: Term -> Term -> Term
modT a b = app "mod" [ a, b ]

leT :: Term -> Term -> Term
leT a b = app "<=" [ a, b ]

ltT :: Term -> Term -> Term
ltT a b = app "<" [ a, b ]

geT :: Term -> Term -> Term
geT a b = app ">=" [ a, b ]

gtT :: Term -> Term -> Term
gtT a b = app ">" [ a, b ]

-- | How many of the given terms equal the target — the sum-of-ite
-- | cardinality encoding, for hand-size style constraints.
countEq :: Array Term -> Term -> Term
countEq ts target = addT (map (\t -> ite (eqT t target) (intLit 1) (intLit 0)) ts)

-- | Read a model value that should be a bare atom (an Int literal or
-- | an enum constructor).
lookupAtom :: Model -> String -> Maybe String
lookupAtom m name = Map.lookup name m >>= case _ of
  Atom v -> Just v
  _ -> Nothing

-- | Read a model value that should be an Int, negative ones included
-- | (z3 writes −3 as `(- 3)`).
lookupInt :: Model -> String -> Maybe Int
lookupInt m name = Map.lookup name m >>= readInt

-- | An Int numeral as the solver writes it: `7`, or `(- 7)` for a
-- | negative. `Nothing` for anything else, including numerals outside
-- | PureScript's 32-bit `Int`.
readInt :: SExpr -> Maybe Int
readInt = case _ of
  Atom digits -> numeral digits
  List [ Atom "-", Atom digits ] -> negate <$> numeral digits
  _ -> Nothing
  where
  numeral digits =
    if digits /= "" && Array.all isDigit (String.toCodePointArray digits) then Int.fromString digits
    else Nothing
  isDigit c = c >= String.codePointFromChar '0' && c <= String.codePointFromChar '9'
