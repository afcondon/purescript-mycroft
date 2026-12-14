-- | The pure half of the veneer: every command's wire form, the script
-- | printer, the term builders (the empty cases included), and reading
-- | Int numerals back. No solver needed.
module Test.Mycroft.CommandSpec (run) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import Mycroft.SExpr (SExpr(..), print)
import Mycroft.SmtLib (Command(..), Term(..), addT, andT, distinct, divT, geT, gtT, intLit, leT, ltT, modT, mulT, negT, orT, printCommand, printScript, readInt, subT, tBool, tInt, var)
import Test.Assert (assertEqual)

run :: Effect Unit
run = do
  log "Command: the 1.0 veneer's wire forms are unchanged"
  golden (SetOption ":produce-models" "true") "(set-option :produce-models true)"
  golden (DeclareEnum { name: "Color", ctors: [ "red", "green" ] })
    "(declare-datatypes ((Color 0)) (((red) (green))))"
  golden (DeclareConst "x" tInt) "(declare-const x Int)"
  golden (DeclareFun "f" [ tInt, tBool ] tInt) "(declare-fun f (Int Bool) Int)"
  golden (Assert (gtT (var "x") (intLit 5))) "(assert (> x 5))"
  golden (AssertNamed "a" (var "p")) "(assert (! p :named a))"
  golden CheckSat "(check-sat)"
  golden GetModel "(get-model)"
  golden GetUnsatCore "(get-unsat-core)"
  golden Push "(push 1)"
  golden Pop "(pop 1)"

  log "Command: the optimisation and assumption commands"
  golden (Minimize (var "x")) "(minimize x)"
  golden (Maximize (addT [ var "x", var "y" ])) "(maximize (+ x y))"
  golden (AssertSoft { weight: 3, group: Just "prefs" } (var "p"))
    "(assert-soft p :weight 3 :id prefs)"
  golden (AssertSoft { weight: 1, group: Nothing } (var "p")) "(assert-soft p :weight 1)"
  golden GetObjectives "(get-objectives)"
  golden (CheckSatAssuming [ var "p", Term (List [ Atom "not", Atom "q" ]) ])
    "(check-sat-assuming (p (not q)))"
  golden GetUnsatAssumptions "(get-unsat-assumptions)"
  golden (GetValue [ var "x", negT (var "x") ]) "(get-value (x (- x)))"
  golden (GetInfo ":reason-unknown") "(get-info :reason-unknown)"

  log "Command: a script prints one command to a line"
  assertEqual
    { actual: printScript
        [ DeclareConst "x" tInt
        , Assert (leT (intLit 0) (var "x"))
        , Minimize (var "x")
        , CheckSat
        , GetObjectives
        ]
    , expected:
        "(declare-const x Int)\n(assert (<= 0 x))\n(minimize x)\n(check-sat)\n(get-objectives)\n"
    }
  assertEqual { actual: printScript [], expected: "" }

  log "Terms: empty connectives are their identities"
  term (andT []) "true"
  term (orT []) "false"
  term (addT []) "0"
  term (mulT []) "1"
  term (distinct []) "true"

  log "Terms: one-element connectives keep their operator (z3 takes them)"
  term (andT [ var "p" ]) "(and p)"
  term (orT [ var "p" ]) "(or p)"
  term (addT [ var "x" ]) "(+ x)"
  term (distinct [ var "x" ]) "(distinct x)"

  log "Terms: comparison and arithmetic"
  term (leT (var "a") (var "b")) "(<= a b)"
  term (ltT (var "a") (var "b")) "(< a b)"
  term (geT (var "a") (var "b")) "(>= a b)"
  term (gtT (var "a") (var "b")) "(> a b)"
  term (subT (var "a") (var "b")) "(- a b)"
  term (negT (var "a")) "(- a)"
  term (mulT [ intLit 2, var "a" ]) "(* 2 a)"
  term (divT (var "a") (intLit 3)) "(div a 3)"
  term (modT (var "a") (intLit 3)) "(mod a 3)"
  term (intLit (-7)) "(- 7)"
  term (intLit (-2147483647 - 1)) "(- 2147483648)"

  log "readInt: numerals, negatives, and what is not an Int"
  assertEqual { actual: readInt (Atom "42"), expected: Just 42 }
  assertEqual { actual: readInt (List [ Atom "-", Atom "7" ]), expected: Just (-7) }
  assertEqual { actual: readInt (Atom "0"), expected: Just 0 }
  assertEqual { actual: readInt (Atom "oo"), expected: Nothing }
  assertEqual { actual: readInt (Atom "true"), expected: Nothing }
  assertEqual { actual: readInt (Atom "-7"), expected: Nothing }
  assertEqual { actual: readInt (Atom "99999999999"), expected: Nothing }
  assertEqual
    { actual: readInt (List [ Atom "*", List [ Atom "-", Atom "1" ], Atom "oo" ])
    , expected: Nothing
    }

golden :: Command -> String -> Effect Unit
golden c expected = assertEqual { actual: printCommand c, expected }

term :: Term -> String -> Effect Unit
term (Term t) expected = assertEqual { actual: print t, expected }
