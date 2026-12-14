-- | Integration against a real z3 for the optimisation and assumption
-- | commands: objectives and their values read back, lexicographic
-- | against box priority, soft assertions dropped, checks under
-- | assumptions with the blame named, values (negative ones) read back,
-- | a script sent as values, and a time limit. Needs `z3` on PATH.
-- | Each beat takes a fresh solver, since objectives outlive scopes.
module Test.Mycroft.OptimizationSpec (run) where

import Prelude

import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff, Milliseconds(..))
import Effect.Class (liftEffect)
import Effect.Console (log)
import Mycroft.SExpr (SExpr(..))
import Mycroft.SmtLib (Command(..), ObjectivePriority(..), Result(..), Term, addT, andT, assert, assertSoft, checkSat, checkSatAssuming, declareConst, eqT, geT, getModel, getObjectives, getReasonUnknown, getStatistics, getUnsatAssumptions, getValue, gtT, intLit, leT, lookupInt, lookupAtom, maximize, minimize, mulT, notT, produceModels, produceUnsatAssumptions, readInt, runCommand, runScript, setObjectivePriority, setTimeLimit, tBool, tInt, var)
import Mycroft.Solver (Solver, newSolver, stop, z3Config)
import Test.Assert (assertEqual, assertTrue')

run :: Aff Unit
run = do
  liftEffect (log "Optimise: lexicographic objectives, read back in order")
  -- x, y in [0, 10] with x + y >= 12: whichever is minimised first
  -- gets 2, and the other is left 10
  session \s -> do
    { x, y } <- twelve s
    minimize s x
    minimize s y
    r <- checkSat s
    liftEffect (assertEqual { actual: r, expected: Sat })
    objectives <- getObjectives s
    liftEffect do
      assertEqual { actual: map _.objective objectives, expected: [ x, y ] }
      assertEqual { actual: map (readInt <<< _.value) objectives, expected: [ Just 2, Just 10 ] }
    m <- getModel s
    liftEffect (assertEqual { actual: lookupInt m "x", expected: Just 2 })

  liftEffect (log "Optimise: the order of the objectives is the priority")
  session \s -> do
    { x, y } <- twelve s
    minimize s y
    minimize s x
    _ <- checkSat s
    objectives <- getObjectives s
    liftEffect (assertEqual { actual: map (readInt <<< _.value) objectives, expected: [ Just 2, Just 10 ] })
    m <- getModel s
    liftEffect (assertEqual { actual: lookupInt m "x", expected: Just 10 })

  liftEffect (log "Optimise: box priority optimises each objective alone")
  session \s -> do
    setObjectivePriority s Box
    { x, y } <- twelve s
    minimize s x
    minimize s y
    _ <- checkSat s
    objectives <- getObjectives s
    liftEffect (assertEqual { actual: map (readInt <<< _.value) objectives, expected: [ Just 2, Just 2 ] })

  liftEffect (log "Optimise: maximize, and a negative optimum")
  session \s -> do
    z <- declareConst s "z" tInt
    assert s (andT [ leT (intLit (-9)) z, leT z (intLit 4) ])
    maximize s (mulT [ intLit (-1), z ])
    _ <- checkSat s
    objectives <- getObjectives s
    liftEffect (assertEqual { actual: map (readInt <<< _.value) objectives, expected: [ Just 9 ] })
    m <- getModel s
    liftEffect (assertEqual { actual: lookupInt m "z", expected: Just (-9) })

  liftEffect (log "Soft: the cheaper of two conflicting soft assertions is dropped")
  session \s -> do
    p <- declareConst s "p" tBool
    assertSoft s { weight: 2, group: Just "prefs" } p
    assertSoft s { weight: 5, group: Just "prefs" } (notT p)
    r <- checkSat s
    liftEffect (assertEqual { actual: r, expected: Sat })
    m <- getModel s
    liftEffect (assertEqual { actual: lookupAtom m "p", expected: Just "false" })
    objectives <- getObjectives s
    liftEffect do
      assertEqual { actual: map _.objective objectives, expected: [ var "prefs" ] }
      assertEqual { actual: map (readInt <<< _.value) objectives, expected: [ Just 2 ] }

  liftEffect (log "Soft: an impossible soft assertion is dropped; groups are objectives in order")
  session \s -> do
    x <- declareConst s "x" tInt
    assert s (andT [ leT (intLit 0) x, leT x (intLit 10) ])
    assertSoft s { weight: 3, group: Nothing } (gtT x (intLit 20))
    assertSoft s { weight: 4, group: Just "high" } (geT x (intLit 7))
    minimize s x
    _ <- checkSat s
    objectives <- getObjectives s
    liftEffect do
      assertEqual { actual: map _.objective objectives, expected: [ var "", var "high", x ] }
      -- the ungrouped one cannot hold (3 dropped); x >= 7 outranks
      -- minimising x, so x is 7
      assertEqual { actual: map (readInt <<< _.value) objectives, expected: [ Just 3, Just 0, Just 7 ] }

  liftEffect (log "Assumptions: unsat under assumptions names the blame; nothing persists")
  session \s -> do
    produceUnsatAssumptions s
    p <- declareConst s "p" tBool
    q <- declareConst s "q" tBool
    r <- declareConst s "r" tBool
    assert s (notT (andT [ p, q ]))
    r1 <- checkSatAssuming s [ p, r, q ]
    liftEffect (assertEqual { actual: r1, expected: Unsat })
    blamed <- getUnsatAssumptions s
    liftEffect (assertEqual { actual: Array.sort (map show blamed), expected: Array.sort (map show [ p, q ]) })
    r2 <- checkSatAssuming s [ p, notT r ]
    liftEffect (assertEqual { actual: r2, expected: Sat })
    r3 <- checkSatAssuming s [ notT p, q ]
    liftEffect (assertEqual { actual: r3, expected: Sat })
    r4 <- checkSat s
    liftEffect (assertEqual { actual: r4, expected: Sat })

  liftEffect (log "Values: get-value on terms, negative Ints read back")
  session \s -> do
    x <- declareConst s "x" tInt
    assert s (eqT x (intLit (-7)))
    _ <- checkSat s
    let shifted = addT [ x, intLit 2 ]
    values <- getValue s [ x, shifted ]
    liftEffect do
      assertEqual { actual: map (\(Tuple t _) -> t) values, expected: [ x, shifted ] }
      assertEqual { actual: map (\(Tuple _ v) -> readInt v) values, expected: [ Just (-7), Just (-5) ] }
    none <- getValue s []
    liftEffect (assertEqual { actual: Array.length none, expected: 0 })
    m <- getModel s
    liftEffect (assertEqual { actual: lookupInt m "x", expected: Just (-7) })

  liftEffect (log "Script: a script built as values, sent, then optimised")
  session \s -> do
    let a = var "a"
    runScript s
      [ DeclareConst "a" tInt
      , Assert (gtT a (intLit 3))
      , Minimize a
      ]
    r <- checkSat s
    liftEffect (assertEqual { actual: r, expected: Sat })
    objectives <- getObjectives s
    liftEffect (assertEqual { actual: map (readInt <<< _.value) objectives, expected: [ Just 4 ] })
    name <- runCommand s (GetInfo ":name")
    liftEffect (assertEqual { actual: name, expected: List [ Atom ":name", Atom "\"Z3\"" ] })

  liftEffect (log "Limits: a time limit gives Unknown, and the reason says why")
  session \s -> do
    setTimeLimit s (Milliseconds 50.0)
    -- x³ + y³ = z³ has no positive solutions, which z3 cannot prove
    xs <- declareConst s "fx" tInt
    ys <- declareConst s "fy" tInt
    zs <- declareConst s "fz" tInt
    assert s (andT [ gtT xs (intLit 1), gtT ys (intLit 1), gtT zs (intLit 1) ])
    assert s (eqT (addT [ mulT [ xs, xs, xs ], mulT [ ys, ys, ys ] ]) (mulT [ zs, zs, zs ]))
    r <- checkSat s
    liftEffect (assertEqual { actual: r, expected: Unknown })
    reason <- getReasonUnknown s
    liftEffect (assertEqual { actual: reason, expected: "timeout" })
    statistics <- getStatistics s
    liftEffect (assertTrue' "statistics report the time" (Map.member "time" statistics))

-- | Two Ints in [0, 10] summing to at least 12.
twelve :: Solver -> Aff { x :: Term, y :: Term }
twelve s = do
  x <- declareConst s "x" tInt
  y <- declareConst s "y" tInt
  assert s (andT [ leT (intLit 0) x, leT x (intLit 10), leT (intLit 0) y, leT y (intLit 10) ])
  assert s (geT (addT [ x, y ]) (intLit 12))
  pure { x, y }

session :: (Solver -> Aff Unit) -> Aff Unit
session body = do
  s <- newSolver z3Config
  produceModels s
  body s
  stop s
