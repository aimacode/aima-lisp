# aima-lisp [![tests](https://github.com/aimacode/aima-lisp/actions/workflows/tests.yml/badge.svg)](https://github.com/aimacode/aima-lisp/actions/workflows/tests.yml) [![license](https://img.shields.io/github/license/aimacode/aima-lisp)](LICENSE)

Common Lisp code for the book *[Artificial Intelligence: A Modern Approach](https://aima.cs.berkeley.edu)*.

This was the original code base of the book (1995), written for its earlier editions (the last version is from 2002); the algorithms of the 4th edition have since been added next to the original code.

## Installation

Clone the repository where ASDF looks for systems (e.g., `~/common-lisp/`), or register `aima.asd` by hand, then load the system `aima` and run its tests; with SBCL:

```sh
git clone --recurse-submodules https://github.com/aimacode/aima-lisp.git
cd aima-lisp
sbcl --non-interactive \
  --eval '(require "asdf")' \
  --eval '(asdf:load-asd (truename "aima.asd"))' \
  --eval '(asdf:test-system "aima")'
```

`(asdf:load-system "aima")` loads every subsystem into `CL-USER`. Without ASDF, `(load "aima.lisp")` followed by `(aima-load 'all)` does the same, `(aima-load 'search)` loads a single subsystem, and `(test 'all)` runs the test examples. The [user guide](doc/user.html) and the [overview](doc/overview.html) document the code.

## Index of algorithms

One row per algorithm, in the order of the book, with the same rows in every [aimacode](https://github.com/aimacode) repository. Figure is the figure of the 4th edition, or "(3e)" after the figure of an algorithm whose pseudocode is only in the 3rd edition; § gives the section of the 4th edition for an algorithm described in the text, and — marks an algorithm that is not in the book. The names link to the pseudocode in [aima-pseudocode](https://github.com/aimacode/aima-pseudocode).

| Figure | Name (in 4th edition) | Code | Tests |
|:------:|:----------------------|:-----|:------|
| 2.7 | [TABLE-DRIVEN-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/Table-Driven-Agent.md) | [`make-table-driven-agent-program`](agents/agents/reflex-agents.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| 2.8 | [REFLEX-VACUUM-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/Reflex-Vacuum-Agent.md) | [`reactive-vacuum-agent`](agents/agents/vacuum.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| 2.10 | [SIMPLE-REFLEX-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/Simple-Reflex-Agent.md) | [`make-simple-reflex-agent-program`](agents/agents/reflex-agents.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| 2.12 | [MODEL-BASED-REFLEX-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/Model-Based-Reflex-Agent.md) | [`make-model-based-reflex-agent-program`](agents/agents/reflex-agents.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| §2.1 | Table-Driven-Vacuum-Agent | [`*two-square-vacuum-table*`](agents/agents/reflex-agents.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| §2.4.2 | Random-Agent-Program | [`make-random-agent-program`](agents/agents/reflex-agents.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| §2.4.2 | Random-Vacuum-Agent | [`random-vacuum-agent`](agents/agents/vacuum.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| §2.4.3 | Model-Based-Vacuum-Agent | [`make-model-based-vacuum-program`](agents/agents/reflex-agents.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| — | Environment-Simulator | [`run-environment`](agents/environments/basic-env.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| 3.7 | [BEST-FIRST-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Tree-Search-and-Graph-Search.md) | [`best-first-search`](search/algorithms/simple.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 3.9 | [BREADTH-FIRST-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Breadth-First-Search.md) | [`breadth-first-search`](search/algorithms/simple.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 3.9 | [UNIFORM-COST-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Uniform-Cost-Search.md) | [`uniform-cost-search`](search/algorithms/simple.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 3.12 | [DEPTH-LIMITED-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Depth-Limited-Search.md) | [`depth-limited-search`](search/algorithms/simple.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 3.12 | [ITERATIVE-DEEPENING-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Iterative-Deepening-Search.md) | [`iterative-deepening-search`](search/algorithms/simple.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 3.14 | [BIBF-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/BiBF-Search.md) | [`bibf-search`](search/algorithms/bidirectional.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 3.22 | [RECURSIVE-BEST-FIRST-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Recursive-Best-First-Search.md) | [`recursive-best-first-search`](search/algorithms/rbfs.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 3.1 (3e) | [SIMPLE-PROBLEM-SOLVING-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/Simple-Problem-Solving-Agent.md) | [`problem-solving-agent`](search/agents/ps-agents.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 3.7 (3e) | [TREE-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Tree-Search-and-Graph-Search.md) | [`general-search`](search/algorithms/simple.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 3.7 (3e) | [GRAPH-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Tree-Search-and-Graph-Search.md) | [`graph-search`](search/algorithms/repeated.lisp), [`breadth-first-graph-search`](search/algorithms/repeated.lisp), [`depth-first-graph-search`](search/algorithms/repeated.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3.1 | Romania | [`*romania-map*`](search/domains/route-finding.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3.2.1 | Eight-Puzzle | [`*8-puzzle-goal*`](search/domains/puzzle8.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3.2.1 | N-Queens-Problem | [`make-nqueens-problem`](search/domains/nqueens.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3.2.2 | Traveling-Salesman-Problem | [`make-tsp-problem`](search/domains/tsp.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3.4.3 | Depth-First-Search | [`depth-first-search`](search/algorithms/simple.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3.4.5 | Bidirectional-Search | [`bidirectional-search`](search/algorithms/bidirectional.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3.5.1 | Greedy-Best-First-Search | [`greedy-search`](search/algorithms/simple.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3.5.2 | A\*-Search | [`A*-search`](search/algorithms/repeated.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3.5.5 | [SMA\*](https://github.com/aimacode/aima-pseudocode/blob/master/md/SMA-Star.md) | [`sma*-search`](search/algorithms/sma-star.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3.5.5 | Iterative-Deepening-A\*-Search | [`tree-ida*-search`](search/algorithms/ida.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | Pour-Problem | [`pour-problem`](search/domains/pour.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | Grid-Problem | [`grid-problem`](search/domains/grid-problem.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 4.2 | [HILL-CLIMBING](https://github.com/aimacode/aima-pseudocode/blob/master/md/Hill-Climbing.md) | [`hill-climbing-search`](search/algorithms/iterative.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 4.4 | [SIMULATED-ANNEALING](https://github.com/aimacode/aima-pseudocode/blob/master/md/Simulated-Annealing.md) | [`simulated-annealing-search`](search/algorithms/iterative.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 4.7 | [GENETIC-ALGORITHM](https://github.com/aimacode/aima-pseudocode/blob/master/md/Genetic-Algorithm.md) | [`genetic-algorithm`](search/algorithms/genetic.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 4.10 | [AND-OR-GRAPH-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/And-Or-Graph-Search.md) | [`and-or-graph-search`](search/algorithms/and-or.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 4.20 | [ONLINE-DFS-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/Online-DFS-Agent.md) | [`make-online-dfs-agent-program`](search/agents/online-agents.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 4.23 | [LRTA\*-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/LRTAStar-Agent.md) | [`make-lrta*-agent-program`](search/agents/online-agents.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §4.1.1 | Stochastic-Hill-Climbing | [`stochastic-hill-climbing-search`](search/algorithms/iterative.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §4.1.1 | First-Choice-Hill-Climbing | [`first-choice-hill-climbing-search`](search/algorithms/iterative.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §4.1.1 | Random-Restart-Hill-Climbing | [`random-restart-search`](search/algorithms/iterative.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §4.1.3 | Local-Beam-Search | [`local-beam-search`](search/algorithms/local-beam.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §4.3.1 | Erratic-Vacuum-World | [`erratic-vacuum-problem`](search/domains/erratic-vacuum.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §4.5.1 | Online-Search-Problem | [`online-graph-problem`](search/agents/online-agents.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §4.5.3 | One-Dimensional-State-Space | [`make-one-dim-state-space-problem`](search/agents/online-agents.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | Peak-Finding-Problem | [`peak-finding-problem`](search/domains/peak-finding.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 5.3 | [MINIMAX-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Minimax-Decision.md) | [`minimax-decision`](search/algorithms/minimax.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 5.7 | [ALPHA-BETA-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Alpha-Beta-Search.md) | [`alpha-beta-decision`](search/algorithms/minimax.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 5.11 | [MONTE-CARLO-TREE-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Monte-Carlo-Tree-Search.md) | [`monte-carlo-tree-search`](search/algorithms/mcts.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §5.3.2 | Alpha-Beta-Cutoff-Search | [`alpha-beta-cutoff-decision`](search/algorithms/id-alpha-beta.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §5.3.2 | Iterative-Deepening-Alpha-Beta | [`iterative-deepening-alpha-beta-decision`](search/algorithms/id-alpha-beta.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §5.5 | Expectiminimax | [`expectiminimax-decision`](search/algorithms/expectiminimax.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | Random-Player | [`random-game-agent`](search/agents/ps-agents.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | Play-Game | [`run-game`](search/environments/games.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | Tic-Tac-Toe | [`make-ttt-game`](search/domains/ttt.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 6.3 | [AC-3](https://github.com/aimacode/aima-pseudocode/blob/master/md/AC-3.md) | [`ac-3`](search/algorithms/csp-arc.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 6.5 | [BACKTRACKING-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Backtracking-Search.md) | [`csp-backtracking-search`](search/algorithms/csp.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 6.9 | [MIN-CONFLICTS](https://github.com/aimacode/aima-pseudocode/blob/master/md/Min-Conflicts.md) | [`min-conflicts`](search/algorithms/csp-4e.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 6.11 | [TREE-CSP-SOLVER](https://github.com/aimacode/aima-pseudocode/blob/master/md/Tree-CSP-Solver.md) | [`tree-csp-solver`](search/algorithms/csp-4e.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §6.1.1 | Map-Coloring-CSP | [`make-map-coloring-csp`](search/domains/map-coloring.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §6.1.3 | Cryptarithmetic | [`make-two-two-four-csp`](search/domains/cryptarithmetic.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §6.2.6 | Sudoku | [`make-sudoku-csp`](search/domains/sudoku.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §6.3.1 | Variable-And-Value-Ordering | [`mrv`](search/algorithms/csp-4e.lisp), [`lcv`](search/algorithms/csp-4e.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §6.3.2 | Forward-Checking | [`forward-checking`](search/algorithms/csp-4e.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §6.3.2 | Maintaining-Arc-Consistency | [`mac`](search/algorithms/csp-4e.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §6.4 | N-Queens-CSP | [`make-queens-csp`](search/domains/map-coloring.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §6 | Zebra | [`make-zebra-csp`](search/domains/zebra.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | AC-3b | [`ac-3b`](search/algorithms/csp-arc.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | AC-4 | [`ac-4`](search/algorithms/csp-arc.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | Arc-Heuristics | [`no-arc-heuristic`](search/algorithms/csp-arc.lisp), [`dom-j-up`](search/algorithms/csp-arc.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | N-ary-CSP | [`make-nary-csp`](search/algorithms/csp-nary.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | GAC-Domain-Splitting | [`ac-solver`](search/algorithms/csp-nary.lisp), [`gac`](search/algorithms/csp-nary.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | AC-Search-Solver | [`ac-search-solver`](search/algorithms/csp-nary.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | GAC-Heuristics | [`no-heuristic`](search/algorithms/csp-nary.lisp), [`sat-up`](search/algorithms/csp-nary.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | Crossword | [`make-crossword-csp`](search/domains/crossword.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| — | Kakuro | [`make-kakuro-csp`](search/domains/kakuro.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| 7.1 | [KB-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/KB-Agent.md) | [`make-kb-agent-program`](logic/agents/kb-agent.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 7.10 | [TT-ENTAILS](https://github.com/aimacode/aima-pseudocode/blob/master/md/TT-Entails.md) | [`validity`](logic/algorithms/prop.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 7.13 | [PL-RESOLUTION](https://github.com/aimacode/aima-pseudocode/blob/master/md/PL-Resolution.md) | [`pl-resolution`](logic/algorithms/pl-inference.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 7.15 | [PL-FC-ENTAILS?](https://github.com/aimacode/aima-pseudocode/blob/master/md/PL-FC-Entails.md) | [`pl-fc-entails`](logic/algorithms/pl-inference.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 7.17 | [DPLL-SATISFIABLE?](https://github.com/aimacode/aima-pseudocode/blob/master/md/DPLL-Satisfiable.md) | [`dpll-satisfiable`](logic/algorithms/dpll.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 7.18 | [WALKSAT](https://github.com/aimacode/aima-pseudocode/blob/master/md/WalkSAT.md) | [`walksat`](logic/algorithms/walksat.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 7.20 | [HYBRID-WUMPUS-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/Hybrid-Wumpus-Agent.md) | [`hybrid-wumpus-agent`](logic/agents/hybrid-wumpus-agent.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 7.22 | [SATPLAN](https://github.com/aimacode/aima-pseudocode/blob/master/md/SATPlan.md) | [`satplan`](logic/algorithms/satplan.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| §7.5.2 | Convert-to-CNF | [`->cnf`](logic/algorithms/normal.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| — | DPLL-Branching-Heuristics | [`moms`](logic/algorithms/dpll.lisp), [`momsf`](logic/algorithms/dpll.lisp), [`posit`](logic/algorithms/dpll.lisp), [`zm`](logic/algorithms/dpll.lisp), [`dlis`](logic/algorithms/dpll.lisp), [`dlcs`](logic/algorithms/dpll.lisp), [`jw`](logic/algorithms/dpll.lisp), [`jw2`](logic/algorithms/dpll.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| — | CDCL | [`cdcl-satisfiable`](logic/algorithms/cdcl.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| — | Restart-Strategies | [`no-restart`](logic/algorithms/cdcl.lisp), [`luby`](logic/algorithms/cdcl.lisp), [`glucose`](logic/algorithms/cdcl.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| — | Map-Coloring-SAT | [`make-map-coloring-sat`](logic/domains/map-coloring-sat.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 9.1 | [UNIFY](https://github.com/aimacode/aima-pseudocode/blob/master/md/Unify.md) | [`unify`](logic/algorithms/unify.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 9.3 | [FOL-FC-ASK](https://github.com/aimacode/aima-pseudocode/blob/master/md/FOL-FC-Ask.md) | [`fol-fc-ask`](logic/algorithms/fol-fc.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 9.6 | [FOL-BC-ASK](https://github.com/aimacode/aima-pseudocode/blob/master/md/FOL-BC-Ask.md) | [`back-chain-each`](logic/algorithms/horn.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 9.8 | [APPEND](https://github.com/aimacode/aima-pseudocode/blob/master/md/Append.md) | [`prolog-append`](logic/algorithms/fol-fc.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| §9.1 | Subst | [`subst-bindings`](logic/algorithms/unify.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| §9.5.1 | Convert-to-CNF-FOL | [`->minimal-cnf`](logic/algorithms/fol.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| §9.5.2 | FOL-Resolution | [`fol-resolution`](logic/algorithms/fol-resolution.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| §9.5.5 | Demodulation | [`demodulate`](logic/algorithms/fol-resolution.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| §9.5.5 | Paramodulation | [`paramodulate`](logic/algorithms/fol-resolution.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| §9.5.6 | Subsumption | [`fol-subsumes?`](logic/algorithms/fol-resolution.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| — | Unify-MM | [`unify-mm`](logic/algorithms/unify-mm.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| 11.1 | [AIR-CARGO-TRANSPORT-PROBLEM](https://github.com/aimacode/aima-pseudocode/blob/master/md/Air-Cargo-Transport-Problem.md) | [`make-air-cargo-problem`](planning/domains/air-cargo.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| 11.2 | [SPARE-TIRE-PROBLEM](https://github.com/aimacode/aima-pseudocode/blob/master/md/Spare-Tire-Problem.md) | [`make-spare-tire-problem`](planning/domains/spare-tire.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| 11.4 | [BLOCKS-WORLD](https://github.com/aimacode/aima-pseudocode/blob/master/md/Blocks-World.md) | [`make-blocks-world-problem`](planning/domains/blocks-world.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| 11.7 | [REFINEMENT-HIGH-LEVEL-ACTIONS](https://github.com/aimacode/aima-pseudocode/blob/master/md/Refinement-High-Level-Actions.md) | [`*go-to-sfo-hierarchy*`](planning/domains/go-to-sfo.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| 11.8 | [HIERARCHICAL-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Hierarchical-Search.md) | [`hierarchical-search`](planning/algorithms/hierarchical.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| 11.11 | [ANGELIC-SEARCH](https://github.com/aimacode/aima-pseudocode/blob/master/md/Angelic-Search.md) | [`angelic-search`](planning/algorithms/hierarchical.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| 11.13 | [JOB-SHOP-SCHEDULING-PROBLEM](https://github.com/aimacode/aima-pseudocode/blob/master/md/Job-Shop-Scheduling-Problem.md) | [`make-car-assembly-problem`](planning/domains/job-shop.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| 10.7 (3e) | [HAVE-CAKE-AND-EAT-CAKE-TOO-PROBLEM](https://github.com/aimacode/aima-pseudocode/blob/master/md/Have-Cake-And-Eat-Cake-Too.md) | [`make-have-cake-problem`](planning/domains/have-cake.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| 10.9 (3e) | [GRAPHPLAN](https://github.com/aimacode/aima-pseudocode/blob/master/md/GraphPlan.md) | [`graphplan`](planning/algorithms/graphplan.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| §11.1.3 | Three-Block-Tower | [`make-blocks-world-problem`](planning/domains/blocks-world.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| §11.2.1 | Forward-State-Space-Search | [`forward-planning`](planning/algorithms/state-space.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| §11.2.2 | Backward-State-Space-Search | [`backward-planning`](planning/algorithms/state-space.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| §11.2.4 | Partial-Order-Planner | [`partial-order-planner`](planning/algorithms/partial-order.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| §11.3 | Planning-Heuristics | [`h-cost`](planning/algorithms/state-space.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| §11 | Planning-Graph | [`graphplan-expand`](planning/algorithms/graphplan.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| — | SATPlan-Planning | [`sat-planning`](planning/algorithms/encodings.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| — | CSPlan | [`csp-planning`](planning/algorithms/encodings.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| — | Linearize | [`linearize-plan`](planning/algorithms/graphplan.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| 12.1 | [DT-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/DT-Agent.md) | [`make-dt-agent-program`](uncertainty/agents/decision-agents.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §12.3 | Enumerate-Joint-Ask | [`enumerate-joint-ask`](uncertainty/algorithms/probability.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 13.11 | [ENUMERATION-ASK](https://github.com/aimacode/aima-pseudocode/blob/master/md/Enumeration-Ask.md) | [`enumeration-ask`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 13.13 | [ELIMINATION-ASK](https://github.com/aimacode/aima-pseudocode/blob/master/md/Elimination-Ask.md) | [`elimination-ask`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 13.16 | [PRIOR-SAMPLE](https://github.com/aimacode/aima-pseudocode/blob/master/md/Prior-Sample.md) | [`prior-sample`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 13.17 | [REJECTION-SAMPLING](https://github.com/aimacode/aima-pseudocode/blob/master/md/Rejection-Sampling.md) | [`rejection-sampling`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 13.18 | [LIKELIHOOD-WEIGHTING](https://github.com/aimacode/aima-pseudocode/blob/master/md/Likelihood-Weighting.md) | [`likelihood-weighting`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 13.20 | [GIBBS-ASK](https://github.com/aimacode/aima-pseudocode/blob/master/md/Gibbs-Ask.md) | [`gibbs-ask`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §13.2.3 | Hybrid-Bayesian-Network | [`hybrid-bayes-net`](uncertainty/algorithms/hybrid-bayes-nets.lisp), [`hybrid-bn-probability`](uncertainty/algorithms/hybrid-bayes-nets.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| — | Read-BIF | [`read-bif`](uncertainty/algorithms/read-bif.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 14.4 | [FORWARD-BACKWARD](https://github.com/aimacode/aima-pseudocode/blob/master/md/Forward-Backward.md) | [`forward-backward`](uncertainty/algorithms/hmm.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 14.6 | [FIXED-LAG-SMOOTHING](https://github.com/aimacode/aima-pseudocode/blob/master/md/Fixed-Lag-Smoothing.md) | [`make-fixed-lag-smoother`](uncertainty/algorithms/hmm.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 14.17 | [PARTICLE-FILTERING](https://github.com/aimacode/aima-pseudocode/blob/master/md/Particle-Filtering.md) | [`particle-filtering`](uncertainty/algorithms/hmm.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §14.2.3 | Viterbi | [`hmm-viterbi`](uncertainty/algorithms/hmm.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §14.4 | Kalman-Filter | [`kalman-filter`](uncertainty/algorithms/hmm.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §14.5.3 | DBN-Unrolling | [`dbn-unroll`](uncertainty/algorithms/dbn.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 15.5 | [OUPM](https://github.com/aimacode/aima-pseudocode/blob/master/md/oupm.md) | [`generate-citation-world`](uncertainty/algorithms/oupm.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 15.6 | [NET-VISA](https://github.com/aimacode/aima-pseudocode/blob/master/md/net-visa.md) | [`generate-seismic-world`](uncertainty/algorithms/oupm.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 15.9 | [RADAR](https://github.com/aimacode/aima-pseudocode/blob/master/md/radar.md) | [`generate-radar-world`](uncertainty/algorithms/oupm.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 15.11 | [GENERATE-IMAGE](https://github.com/aimacode/aima-pseudocode/blob/master/md/generate-image.md) | [`generate-image`](uncertainty/algorithms/oupm.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 15.15 | [GENERATE-MARKOV-LETTERS](https://github.com/aimacode/aima-pseudocode/blob/master/md/generate-markov-letters.md) | [`generate-markov-letters`](uncertainty/algorithms/oupm.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 16.9 | [INFORMATION-GATHERING-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/Information-Gathering-Agent.md) | [`make-information-gathering-agent`](uncertainty/agents/decision-agents.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §16.5 | Decision-Network | [`decision-network`](uncertainty/algorithms/decision-networks.lisp), [`decision-network-best-action`](uncertainty/algorithms/decision-networks.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 17.6 | [VALUE-ITERATION](https://github.com/aimacode/aima-pseudocode/blob/master/md/Value-Iteration.md) | [`value-iteration`](uncertainty/algorithms/dp.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 17.9 | [POLICY-ITERATION](https://github.com/aimacode/aima-pseudocode/blob/master/md/Policy-Iteration.md) | [`policy-iteration`](uncertainty/algorithms/dp.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 17.16 | [POMDP-VALUE-ITERATION](https://github.com/aimacode/aima-pseudocode/blob/master/md/POMDP-Value-Iteration.md) | [`pomdp-value-iteration`](uncertainty/algorithms/pomdp.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §17.1 | Sequential-Decision-Environment | [`*4x3-mdp*`](uncertainty/domains/4x3-mdp.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §17.2.2 | Policy-Evaluation | [`value-determination`](uncertainty/algorithms/dp.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §17.5.2 | Dynamic-Decision-Network | [`ddn-lookahead`](uncertainty/algorithms/pomdp.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| 18.1 | [DOUBLES-TENNIS-PROBLEM](https://github.com/aimacode/aima-pseudocode/blob/master/md/Doubles-Tennis-Problem.md) | [`make-doubles-tennis-problem`](multiagent/domains/doubles-tennis.lisp) | [`test-multiagent.lisp`](multiagent/test-multiagent.lisp) |
| §18.2.1 | Dominant-Strategy | [`dominant-strategy`](multiagent/algorithms/game-theory.lisp), [`dominates?`](multiagent/algorithms/game-theory.lisp) | [`test-multiagent.lisp`](multiagent/test-multiagent.lisp) |
| §18.2.1 | Iterated-Dominance | [`iterated-dominance`](multiagent/algorithms/game-theory.lisp) | [`test-multiagent.lisp`](multiagent/test-multiagent.lisp) |
| §18.2.1 | Pure-Nash-Equilibria | [`pure-nash-equilibria`](multiagent/algorithms/game-theory.lisp) | [`test-multiagent.lisp`](multiagent/test-multiagent.lisp) |
| §18.2.1 | Zero-Sum-Game | [`solve-zero-sum-game`](multiagent/algorithms/game-theory.lisp) | [`test-multiagent.lisp`](multiagent/test-multiagent.lisp) |
| §18.3.2 | Shapley-Value | [`shapley-value`](multiagent/algorithms/game-theory.lisp) | [`test-multiagent.lisp`](multiagent/test-multiagent.lisp) |
| §18.3.2 | Core | [`in-core?`](multiagent/algorithms/game-theory.lisp) | [`test-multiagent.lisp`](multiagent/test-multiagent.lisp) |
| §18.4.1 | Contract-Net-Protocol | [`contract-net`](multiagent/algorithms/game-theory.lisp) | [`test-multiagent.lisp`](multiagent/test-multiagent.lisp) |
| §18.4.2 | Vickrey-Auction | [`vickrey-auction`](multiagent/algorithms/game-theory.lisp) | [`test-multiagent.lisp`](multiagent/test-multiagent.lisp) |
| §18.4.3 | Voting | [`plurality-winner`](multiagent/algorithms/game-theory.lisp), [`borda-winner`](multiagent/algorithms/game-theory.lisp), [`condorcet-winner`](multiagent/algorithms/game-theory.lisp) | [`test-multiagent.lisp`](multiagent/test-multiagent.lisp) |
| §18.4.4 | Alternating-Offers-Bargaining | [`alternating-offers-bargaining`](multiagent/algorithms/game-theory.lisp) | [`test-multiagent.lisp`](multiagent/test-multiagent.lisp) |
| 19.5 | [LEARN-DECISION-TREE](https://github.com/aimacode/aima-pseudocode/blob/master/md/Decision-Tree-Learning.md) | [`decision-tree-learning`](learning/algorithms/dtl.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 19.8 | [MODEL-SELECTION](https://github.com/aimacode/aima-pseudocode/blob/master/md/Model-Selection.md) | [`model-selection`](learning/algorithms/model-selection.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 19.11 | [DECISION-LIST-LEARNING](https://github.com/aimacode/aima-pseudocode/blob/master/md/Decision-List-Learning.md) | [`decision-list-learning`](learning/algorithms/dll.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 19.25 | [ADABOOST](https://github.com/aimacode/aima-pseudocode/blob/master/md/AdaBoost.md) | [`adaboost`](learning/algorithms/ensembles.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 19.2 (3e) | [CURRENT-BEST-LEARNING](https://github.com/aimacode/aima-pseudocode/blob/master/md/Current-Best-Learning.md) | [`current-best-learning`](learning/algorithms/knowledge-learning.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 19.3 (3e) | [VERSION-SPACE-LEARNING](https://github.com/aimacode/aima-pseudocode/blob/master/md/Version-Space-Learning.md) | [`version-space-learning`](learning/algorithms/knowledge-learning.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 19.8 (3e) | [MINIMAL-CONSISTENT-DET](https://github.com/aimacode/aima-pseudocode/blob/master/md/Minimal-Consistent-Det.md) | [`minimal-consistent-det`](learning/algorithms/knowledge-learning.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 19.12 (3e) | [FOIL](https://github.com/aimacode/aima-pseudocode/blob/master/md/Foil.md) | [`foil`](learning/algorithms/foil.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §19.2.1 | Restaurant-Data | [`*restaurant-boolean-problem*`](learning/domains/restaurant-boolean.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §19.6.1 | Linear-Regression | [`linear-regression-learning`](learning/algorithms/linear-regression.lisp), [`univariate-linear-regression`](learning/algorithms/linear-regression.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §19.6.4 | Perceptron-Learning | [`perceptron-learning`](learning/algorithms/perceptron.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §19.6.5 | Logistic-Regression | [`logistic-regression-learning`](learning/algorithms/linear-regression.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §19.7.1 | K-Nearest-Neighbors | [`nearest-neighbors-learning`](learning/algorithms/nonparametric.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §19.7.5 | Support-Vector-Machine | [`svm-learning`](learning/algorithms/svm.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §19.8 | Ensemble-Learning | [`ensemble-learning`](learning/algorithms/ensembles.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §19.8.2 | [Random-Forest](https://github.com/aimacode/aima-pseudocode/blob/master/md/Random-Forest.md) | [`random-forest-learning`](learning/algorithms/ensembles.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §19.8.6 | Weighted-Majority | [`weighted-majority`](learning/algorithms/ensembles.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §19 | Learning-Curve | [`learning-curve`](learning/algorithms/learning-curves.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| — | Support-Vector-Regression | [`svr-learning`](learning/algorithms/svm.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| — | Weighted-Replicate | [`weighted-replicate`](learning/algorithms/ensembles.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §20.2.2 | Naive-Bayes | [`naive-bayes-learning`](learning/algorithms/naive-bayes.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §20.3.1 | EM-Gaussian-Mixture | [`em-gaussian-mixture`](learning/algorithms/clustering.lisp), [`k-means`](learning/algorithms/clustering.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §20.3.2 | EM-Bayes-Net-Hidden-Variable | [`naive-bayes-em`](learning/algorithms/em.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §20.3.3 | Baum-Welch | [`baum-welch`](learning/algorithms/em.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| — | Gaussian-Naive-Bayes | [`gaussian-naive-bayes-learning`](learning/algorithms/naive-bayes.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 18.24 (3e) | [BACK-PROP-LEARNING](https://github.com/aimacode/aima-pseudocode/blob/master/md/Back-Prop-Learning.md) | [`backprop-learning`](learning/algorithms/multilayer.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §21.1 | Dense-Network | [`make-connected-nn`](learning/algorithms/nn.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §21.3 | Convolution-Pooling-Batch-Normalization | [`convolution-1d`](learning/algorithms/deep-learning.lisp), [`max-pooling-1d`](learning/algorithms/deep-learning.lisp), [`batch-normalize`](learning/algorithms/deep-learning.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §21.4 | Stochastic-Gradient-Descent | [`stochastic-gradient-descent`](learning/algorithms/deep-learning.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §21.4 | [Adam-Optimizer](https://github.com/aimacode/aima-pseudocode/blob/master/md/Adam-Optimizer.md) | [`adam`](learning/algorithms/deep-learning.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §21.6 | Recurrent-Neural-Network | [`rnn-learning`](learning/algorithms/deep-learning.lisp), [`make-simple-rnn`](learning/algorithms/deep-learning.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §21.7.1 | Autoencoder | [`autoencoder-learning`](learning/algorithms/deep-learning.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 22.2 | [PASSIVE-ADP-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/Passive-ADP-Agent.md) | [`make-passive-adp-learner`](learning/agents/passive-adp-learner.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 22.4 | [PASSIVE-TD-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/Passive-TD-Agent.md) | [`make-passive-td-learner`](learning/agents/passive-td-learner.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 22.8 | [Q-LEARNING-AGENT](https://github.com/aimacode/aima-pseudocode/blob/master/md/Q-Learning-Agent.md) | [`make-exploring-tdq-learner`](learning/agents/exploring-tdq-learner.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §22.2.1 | Direct-Utility-Estimation | [`make-passive-lms-learner`](learning/agents/passive-lms-learner.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §22.3.1 | Exploratory-ADP-Agent | [`make-exploring-adp-learner`](learning/agents/exploring-adp-learner.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §22.3.3 | SARSA-Agent | [`make-exploring-sarsa-learner`](learning/agents/exploring-sarsa-learner.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| 23.5 | [CYK-PARSE](https://github.com/aimacode/aima-pseudocode/blob/master/md/CYK-Parse.md) | [`cyk-parse`](language/algorithms/cyk-parse.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| 23.8 | [SENTENCE-TREE](https://github.com/aimacode/aima-pseudocode/blob/master/md/Sentence-Tree.md) | [`*sentence-tree*`](language/domains/prob-grammars.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| 22.1 (3e) | [HITS](https://github.com/aimacode/aima-pseudocode/blob/master/md/Hits.md) | [`hits`](language/algorithms/information-retrieval.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| §23.1 | Viterbi-Segmentation | [`viterbi-segment`](language/algorithms/ngrams.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| §23.1.2 | N-Gram-Models | [`make-ngram-model`](language/algorithms/ngrams.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| §23.1.3 | N-Gram-Char-Model | [`make-ngram-char-model`](language/algorithms/ngrams.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| §23.3 | Chart-Parse | [`chart-parse`](language/algorithms/chart-parse.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| §23.3 | Parsing-As-Search | [`astar-search-parsing`](language/algorithms/parsing-search.lisp), [`beam-search-parsing`](language/algorithms/parsing-search.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| §23 | IR-System | [`make-ir-system`](language/algorithms/information-retrieval.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| — | Shift-Decoder | [`shift-decode`](language/algorithms/decoders.lisp), [`shift-encode`](language/algorithms/decoders.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| — | Permutation-Decoder | [`permutation-decode`](language/algorithms/decoders.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| §25.3.1 | Edge-Detection | [`gradient-edge-detector`](perception/algorithms/vision.lisp), [`laplacian-edge-detector`](perception/algorithms/vision.lisp) | [`test-perception.lisp`](perception/test-perception.lisp) |
| §25.3.3 | Optical-Flow | [`sum-squared-difference`](perception/algorithms/vision.lisp) | [`test-perception.lisp`](perception/test-perception.lisp) |
| §25.3.4 | Segmentation | [`group-contour-detection`](perception/algorithms/vision.lisp), [`image-to-graph`](perception/algorithms/vision.lisp) | [`test-perception.lisp`](perception/test-perception.lisp) |
| §25.5 | ROI-Pooling | [`pool-rois`](perception/algorithms/vision.lisp), [`pool-roi`](perception/algorithms/vision.lisp) | [`test-perception.lisp`](perception/test-perception.lisp) |
| §25 | Histogram-Of-Oriented-Gradients | [`hog`](perception/algorithms/vision.lisp) | [`test-perception.lisp`](perception/test-perception.lisp) |
| 26.6 | [MONTE-CARLO-LOCALIZATION](https://github.com/aimacode/aima-pseudocode/blob/master/md/Monte-Carlo-Localization.md) | [`monte-carlo-localization`](robotics/algorithms/mcl.lisp) | [`test-robotics.lisp`](robotics/test-robotics.lisp) |
| 29.1 (3e) | [POWERS-OF-2](https://github.com/aimacode/aima-pseudocode/blob/master/md/Powers-Of-2.md) | [`make-powers-of-2`](utilities/generators.lisp) | [`test-utilities.lisp`](utilities/test-utilities.lisp) |

### Data structures

| Figure | Name (in 4th edition) | Code | Tests |
|:------:|:----------------------|:-----|:------|
| §2 | Agent | [`agent`](agents/environments/basic-env.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| §2 | Environment | [`environment`](agents/environments/basic-env.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §2 | XY-Environment | [`grid-environment`](agents/environments/grid-env.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| §2 | Vacuum-World | [`two-square-vacuum-world`](agents/environments/two-square-vacuum.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| §3 | Problem | [`problem`](search/algorithms/problems.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3 | Node | [`node`](search/algorithms/problems.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §3 | Queue | [`make-empty-queue`](utilities/queue.lisp), [`enqueue-by-priority`](utilities/queue.lisp) | [`test-utilities.lisp`](utilities/test-utilities.lisp) |
| §5 | Stochastic-Game | [`chance-game-tree`](search/algorithms/expectiminimax.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §5 | Game | [`game`](search/environments/games.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §6 | CSP | [`csp`](search/algorithms/csp-4e.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| §7 | Wumpus-World | [`wumpus-world`](agents/environments/wumpus.lisp) | [`test-agents.lisp`](agents/test-agents.lisp) |
| §7 | KB | [`tell`](logic/algorithms/pl-inference.lisp), [`ask`](logic/algorithms/pl-inference.lisp), [`retract`](logic/algorithms/pl-inference.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| §7 | Propositional-Logic-Sentence | [`->prefix`](logic/algorithms/infix.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| §11 | Planning-Problem | [`planning-problem`](planning/algorithms/pddl.lisp), [`action-schema`](planning/algorithms/pddl.lisp) | [`test-planning.lisp`](planning/test-planning.lisp) |
| §12 | Probability-Distribution | [`prob-dist`](uncertainty/algorithms/probability.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §13 | Bayesian-Network | [`bayes-net`](uncertainty/algorithms/bayes-nets.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §14 | Hidden-Markov-Model | [`hmm`](uncertainty/algorithms/hmm.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §14 | Dynamic-Bayesian-Network | [`dynamic-bayes-net`](uncertainty/algorithms/dbn.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §17 | Markov-Decision-Process | [`mdp`](uncertainty/domains/mdp.lisp) | [`test-uncertainty.lisp`](uncertainty/test-uncertainty.lisp) |
| §19 | Data-Set | [`learning-problem`](learning/algorithms/inductive-learning.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §20 | Counting-Probability-Distribution | [`make-counting-distribution`](learning/algorithms/naive-bayes.lisp), [`counting-probability`](learning/algorithms/naive-bayes.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| §23 | Grammar | [`grammar`](language/algorithms/chart-parse.lisp) | [`test-language.lisp`](language/test-language.lisp) |
| §23 | Probabilistic-Grammar | [`pcfg`](language/algorithms/cyk-parse.lisp) | [`test-language.lisp`](language/test-language.lisp) |

### Other code in this repository

| Name | Code | Tests |
|:-----|:-----|:------|
| FOL KB queried by resolution | [`fol-kb`](logic/algorithms/fol.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| Shopping world | [`shopping-world`](logic/environments/shopping.lisp) | [`test-logic.lisp`](logic/test-logic.lisp) |
| Q-iteration | [`q-iteration`](learning/algorithms/q-iteration.lisp) | [`test-learning.lisp`](learning/test-learning.lisp) |
| Missionaries and cannibals | [`cannibal-problem`](search/domains/cannibals.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| Path planning among polygonal obstacles | [`make-path-planning-problem`](search/domains/path-planning.lisp) | [`test-search.lisp`](search/test-search.lisp) |
| Binary search trees | [`create-sorted-tree`](utilities/binary-tree.lisp) | [`test-utilities.lisp`](utilities/test-utilities.lisp) |

## Contributing

Every change must keep the test examples passing (`(asdf:test-system "aima")`, run by CI on every push and pull request); please open one pull request per change.

## Authors

In order of the lines they wrote in the current files: [Donato Meoli](https://github.com/dmeoli), [Peter Norvig](https://github.com/norvig); see also [all the contributors](https://github.com/aimacode/aima-lisp/graphs/contributors).

## Other aimacode projects

[`aima-python`](https://github.com/aimacode/aima-python) · [`aima-java`](https://github.com/aimacode/aima-java) · [`aima-csharp`](https://github.com/aimacode/aima-csharp) · [`aima-scala`](https://github.com/aimacode/aima-scala) · [`aima-julia`](https://github.com/aimacode/aima-julia) · [`aima-javascript`](https://github.com/aimacode/aima-javascript) · [`aima-pseudocode`](https://github.com/aimacode/aima-pseudocode) · [`aima-exercises`](https://github.com/aimacode/aima-exercises) · [`aima-data`](https://github.com/aimacode/aima-data) · [`aima-glossary`](https://github.com/aimacode/aima-glossary)
