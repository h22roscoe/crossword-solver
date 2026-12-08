# crossword-solver

My Masters project at Imperial (2018): a solver for cryptic crossword clues, written in Haskell. It went on to inform a published paper and [Crossword Genius](https://www.crosswordgenius.com).

> **Status:** this is the code as I left it in 2018. It doesn't build yet: there's no cabal file and the data files it reads aren't in the repo. See [Getting it running](#getting-it-running).

## How it works

A cryptic clue has a definition at one end and wordplay for the rest. In *Companion shredded corset (6)*, "companion" is the definition and "shredded corset" is the wordplay: "shredded" says to rearrange the letters of "corset", which gives ESCORT.

The solver:

1. Tries each short run of words at either end of the clue as the definition.
2. Parses the rest into trees of wordplay: anagrams, hidden words, reversals, insertions, subtractions, charades, homophones, odd or even letters and so on. Indicator words like "shredded" say which.
3. Evaluates each tree into candidate answers, using synonyms, abbreviations and the answer length to prune.
4. Keeps the answers that are real words and match the definition.

There's also a backwards solver: it starts from words that fit the definition and checks whether the wordplay can make them, which is how the benchmarks are scored.

There are two parsers. `OldParser` spots indicators from the hand-written lists in `Indicators.hs`. `Parser` asks a small neural network instead (the Python code, trained on [ConceptNet Numberbatch](https://github.com/commonsense/conceptnet-numberbatch) word vectors), served locally by `app.py`.

## What's here

| Files | What they do |
| --- | --- |
| `Types.hs` | Clues, parse trees and answers |
| `Parser.hs`, `OldParser.hs` | Turn a clue into parse trees |
| `Evaluation.hs`, `Constraints.hs`, `LengthFunctions.hs` | Turn parse trees into answers |
| `Solver.hs`, `Learn.hs` | Solving forwards and backwards |
| `Databases.hs`, `Synonyms.hs`, `Indicators.hs`, `IndicatorPredicates.hs`, `Stemmer.hs` | Word lists, synonyms, abbreviations, homophones and indicators |
| `ReverseDictionary.hs`, `ConceptNet.hs`, `Classify.hs` | Online lookups ([Datamuse](https://www.datamuse.com/api/), ConceptNet) and the local classifier |
| `Clues.hs`, `Benchmarks/` | Test clues, and over 6,000 published clues with answers (Guardian, Everyman and others) |
| `Analyse.hs` | Run the benchmarks and compare the two parsers |
| `app.py`, `train.py`, `ind_data.py`, `ind_similarity.py` | The indicator classifier |

## Getting it running

It was run from GHCi (`main` is just `error "No main"`). To run it again it needs:

- A cabal file, and a GHC that builds it.
- The data files in `data/`, which were never committed: a word list, a thesaurus, lists of first names, and for the classifier the Numberbatch vectors and a trained model. They'll have to be rebuilt from public sources, or found.
- ConceptNet's public API is offline now; Datamuse still works.
