#lang racket/base

;; The engine, re-exported from its stages in engine/, read in this order:
;;
;;   program.rkt       facts, rules, matching
;;   order.rkt         the BDD variable order of base facts
;;   index.rkt         fact indexes and join order
;;   timing.rkt        phase timers for the benchmarks
;;   rounds.rkt        rounds: semi-naive evaluation with guards
;;   magic.rkt         relevant predicates and the magic-set rewrite
;;   ground.rkt        ground first 1: the ground program and its components
;;   eliminate.rkt     ground first 2: Gaussian elimination of a cycle
;;   ground-first.rkt  ground first 3: guards by component
;;   run.rkt           run-datalog, which picks the strategy
;;   inference.rkt     probabilities and observations over guards
(require "pmf.rkt"
         "hash-set.rkt"
         "guards.rkt"
         "engine/program.rkt"
         "engine/order.rkt"
         "engine/index.rkt"
         "engine/timing.rkt"
         "engine/rounds.rkt"
         "engine/magic.rkt"
         "engine/ground.rkt"
         "engine/eliminate.rkt"
         "engine/ground-first.rkt"
         "engine/run.rkt"
         "engine/inference.rkt")
(provide (all-from-out "pmf.rkt"
                       "hash-set.rkt"
                       "guards.rkt"
                       "engine/program.rkt"
                       "engine/order.rkt"
                       "engine/index.rkt"
                       "engine/timing.rkt"
                       "engine/rounds.rkt"
                       "engine/magic.rkt"
                       "engine/ground.rkt"
                       "engine/eliminate.rkt"
                       "engine/ground-first.rkt"
                       "engine/run.rkt"
                       "engine/inference.rkt"))
