# hasp

**hasp** is a typed algebraic parser combinator library for Haskell designed for a restricted class of unambiguous context-free grammars—those that can be parsed deterministically without backtracking in $O(n)$ linear time. You write regular-expression lexers and grammars using familiar combinators; at compile time, `hasp` statically verifies that your grammar belongs to this deterministic, unambiguous subset, fuses the lexer and parser into a single token-free state machine, and compiles it with Template Haskell into unboxed linear-time code.

Because lexing, tokenization, and combinator dispatch disappear at compile time, `hasp` delivers multi-GB/s throughput with minimal allocation—outperforming existing Haskell parser combinators across the board and matching or exceeding production C/C++ and Rust parsers on many formats.

`hasp` is based on the typed grammar calculus and lexer–parser fusion compiler from:

- Neelakantan R. Krishnaswami and Jeremy Yallop (PLDI 2019), [*A Typed, Algebraic Approach to Parsing*](https://www.cl.cam.ac.uk/~jdy22/papers/a-typed-algebraic-approach-to-parsing.pdf) (`asp`)
- Jeremy Yallop, Ningning Xie, and Neel Krishnaswami (PLDI 2023), [*flap: A Deterministic Parser with Fused Lexing*](https://xnning.github.io/papers/pldi23flap.pdf) (`flap`)

---

## Highlights

- **Static unambiguity and guaranteed linear time**: Grammars are checked by a context-free type system before code generation. Ambiguity, left recursion, nullable loops, and lookahead conflicts fail at compile time instead of causing silent bugs or exponential backtracking at runtime.
- **Zero-overhead lexer–parser fusion**: Lexers and grammars are authored as separate, modular components, then fused into a single deterministic automaton at compile time so intermediate tokens and token streams are erased completely.
- **Native-class performance from declarative combinators**: Compiled parsers run in tight unboxed loops with SIMD/SWAR bulk scanning, achieving multi-GB/s throughput and rivaling hand-written C/C++ and Rust parsers.
- **Zero-copy generic inputs**: Write a lexer and grammar once and compile specialized zero-copy parsers for strict `ByteString`, `Text`, `ShortByteString`, or `String`.
- **Structured error diagnostics without hot-path overhead**: UTF-8 line/column locations, expected-token sets, and caret-annotated snippets are computed strictly on the cold error path.

---

## Quick Start

### 1. Define a Lexer and Grammar

Place your token tags, lexer, and grammar in a module (e.g. `ArithGrammar.hs`) so Template Haskell can compile them in a downstream module:

```haskell
{-# LANGUAGE TemplateHaskell #-}

module ArithGrammar where

import Data.ByteString (ByteString)
import Hasp
import qualified Hasp.Lexer as L
import qualified Hasp.Regex as R

data ArithTok a where
  TInt   :: ArithTok Int
  TPlus  :: ArithTok ()
  TMinus :: ArithTok ()
  TMul   :: ArithTok ()
  TLP    :: ArithTok ()
  TRP    :: ArithTok ()

$(deriveToken ''ArithTok)

arithLexer :: L.StagedLexer ByteString ArithTok
arithLexer =
  L.lexer
    [ R.plus R.space L.==> L.skip
    , R.plus R.digit L.==> L.emitInt TInt
    , R.char '+'     L.==> L.emit TPlus
    , R.char '-'     L.==> L.emit TMinus
    , R.char '*'     L.==> L.emit TMul
    , R.char '('     L.==> L.emit TLP
    , R.char ')'     L.==> L.emit TRP
    ]

arithGrammar :: StagedGrammar ArithTok Int
arithGrammar = fix $ \expr ->
  let atom =
        tok TInt
          <|> between (tok TLP) (tok TRP) expr
          <?> "integer or '('"
      term  = chainl1 atom (tok TMul $>> [||(*)||])
      addOp = (tok TPlus $>> [||(+)||]) <|> (tok TMinus $>> [||(-)||])
   in chainl1 term addOp
```

### 2. Compile and Run

```haskell
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnboxedTuples #-}

module Main where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Hasp
import ArithGrammar

parseArith :: ByteString -> Either ParseError Int
parseArith = $$(compileParser arithLexer arithGrammar)

main :: IO ()
main = do
  let okInput  = BS8.pack "1 + 2 * (3 + 4)"
      badInput = BS8.pack "1 + 2 * ()"
  print (parseArith okInput) -- Right 15
  case parseArith badInput of
    Right n  -> print n
    Left err -> putStrLn (prettyParseError badInput err)
```

On `badInput`, `prettyParseError` prints:

```text
<input>:1:10:
  |
1 | 1 + 2 * ()
  |          ^
unexpected ')'
expecting integer or '('
```

To target zero-copy `Text` or `ShortByteString`, change the lexer's input type parameter (`L.StagedLexer Text ArithTok`) and the compiled parser's signature (`Text -> Either ParseError Int`).

### Comparison with `megaparsec`

Here is the same arithmetic parser written in `megaparsec` alongside `hasp`:

```haskell
-- megaparsec                                      | -- hasp
atom :: Parser Int                                 | atom =
atom =                                             |   tok TInt
  lexeme L.decimal                                 |     <|> between (tok TLP) (tok TRP) expr
    <|> between (symbol "(") (symbol ")") expr     |     <?> "integer or '('"
    <?> "integer or '('"                           |
                                                   | term  = chainl1 atom (tok TMul $>> [||(*)||])
term :: Parser Int                                 | addOp = (tok TPlus $>> [||(+)||])
term = chainl1 atom (symbol "*" $> (*))            |     <|> (tok TMinus $>> [||(-)||])
                                                   | expr  = chainl1 term addOp
expr :: Parser Int                                 |
expr = chainl1 term                                | parseArith = $$(compileParser arithLexer arithGrammar)
  ((symbol "+" $> (+)) <|> (symbol "-" $> (-)))    |
```

| Aspect | `megaparsec` / `attoparsec` | `hasp` |
|---|---|---|
| **Combinators** | `<\|>`, `<$>`, `<*>`, `between`, `chainl1`, `<?>` | Same core combinators (`<\|>`, `<$$>`, `<@@>`, `between`, `chainl1`, `<?>`, plus `manyFoldL` / `sepByFoldL`) |
| **Recursion** | Ordinary Haskell recursion | Explicit `fix` / `fix2` / `fix3` so the compiler can inspect and typecheck cycles |
| **Semantic actions** | Ordinary Haskell functions | Typed Template Haskell quotes (`[\|\|(+)\|\|]`) that inline into generated loops |
| **Whitespace & lexing** | Manual `lexeme` / `symbol` wrappers in the grammar | Separate regex lexer fused into parser states at compile time |
| **Ambiguity & left recursion** | Silent shadowing, infinite loops, or backtracking via `try` | Rejected at compile time |
| **Execution model** | Interpreted combinator closures | Single-pass deterministic state machine guaranteed to run in $O(n)$ time |

---

## Benchmarks

### vs. Haskell Parsing Libraries

![Throughput vs. Haskell Parsing Libraries](docs/bench-haskell.svg)

`hasp-fused` is **1.28×–4.30× faster than `flatparse`** across all 10 grammars, **2.2×–17.1× faster than `hasp-unfused`**, **4.8×–10.2× faster than `attoparsec`**, **2.5×–40× faster than `megaparsec`**, **15×–79× faster than `alex+happy`**, and **16×–91× faster than `parsec`**.

<details>
<summary>Full Haskell latency &amp; throughput table (all 7 libraries × 10 grammars)</summary>

| Benchmark | Input | `hasp-fused` | `flatparse` | `megaparsec` | `attoparsec` | `hasp-unfused` | `alex+happy` | `parsec` |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| **http** | 439 KB | **142.9 μs** (3,075 MB/s) | 402.9 μs | 961.7 μs | 865.7 μs | 878.0 μs | 11,224 μs | 12,944 μs |
| **prom** | 394 KB | **250.8 μs** (1,571 MB/s) | 539.2 μs | 1,572 μs | 2,561 μs | 2,311 μs | 13,425 μs | 21,608 μs |
| **json** | 78 KB | **51.6 μs** (1,512 MB/s) | 81.6 μs | 183.1 μs | 419.0 μs | 111.9 μs | 2,094 μs | 2,553 μs |
| **csv** | 624 KB | **454.1 μs** (1,374 MB/s) | 583.3 μs | 1,234 μs | 2,490 μs | 3,705 μs | 21,775 μs | 22,285 μs |
| **toml** | 268 KB | **282.3 μs** (948 MB/s) | 481.3 μs | 3,448 μs | 1,954 μs | 2,056 μs | 11,838 μs | 18,914 μs |
| **pgn** | 256 KB | **390.3 μs** (656 MB/s) | 1,321 μs | 15,676 μs | 3,325 μs | 2,853 μs | 11,820 μs | 14,342 μs |
| **ppm** | 269 KB | **442.4 μs** (608 MB/s) | 616.5 μs | 3,114 μs | 3,115 μs | 7,577 μs | 19,949 μs | 19,521 μs |
| **sexp** | 262 KB | **579.7 μs** (452 MB/s) | 2,490 μs | 3,057 μs | 3,498 μs | 2,879 μs | 12,980 μs | 14,017 μs |
| **dyck** | 30 KB | **136.7 μs** (221 MB/s) | 186.2 μs | 336.5 μs | 656.2 μs | 1,491 μs | 3,405 μs | 2,241 μs |
| **arith** | 262 KB | **1,769 μs** (148 MB/s) | 2,599 μs | 9,503 μs | 10,252 μs | 10,666 μs | 26,428 μs | 44,632 μs |

</details>

### vs. C/C++, Rust, and MetaOCaml (`ocaml-flap`)

![Cross-Language Throughput Comparison](docs/bench-cross-lang.svg)

Across all 10 grammars, `hasp-fused` beats Rust `httparse` on HTTP/1.1, beats both hand-written C and Rust `winnow` on Prometheus, PGN, and S-expressions, matches C++ `simdjson` on JSON and hand-written C on TOML, beats `rust-csv` and `paguroidea` on CSV, beats `winnow` on PPM, and outperforms MetaOCaml `ocaml-flap` by **1.9×–7.5×** across all 6 shared grammars.

---

## Architecture

### Compilation Pipeline

```mermaid
flowchart TD
    G["HOAS Grammar\n(Hasp.Hoas)"] --> AST["De Bruijn Grammar AST\n(Hasp.Grammar)"]
    AST --> TC["Static Typechecker\n(Hasp.Typecheck)\nGuardedness, First/FLast apartness"]
    TC --> DGNF["DGNF Normalization\n(Hasp.DGNF)\nTerminal-guarded NTs & FoldL loops"]

    L["Regex Lexer\n(Hasp.Lexer, Hasp.Regex)"] --> CAN["Lexer Canonicalizer\n(Hasp.Lexer)\nRejects nullable; disjoint rules"]

    DGNF --> FUSE["Lexer–Parser Fusion\n(Hasp.Fusion)\nInlines regexes, erases tokens"]
    CAN --> FUSE

    FUSE --> CG["Staged Codegen\n(Hasp.Codegen.Fused)\nMemoized Brzozowski DFA states"]
    B["Input Backend\n(Hasp.Backend)\nByteString / Text / SBS / String"] --> CG
    CG --> OUT["Unboxed Linear-Time Parser\n(Hasp.Runtime + cbits/hasp_simd.c)"]
```

1. **Grammar Frontend (`Hasp.Hoas`, `Hasp.Grammar`)**: Converts HOAS combinators with explicit `fix`, `share`, and `FoldL` loops into an intrinsically typed de Bruijn AST.
2. **Static Typechecking (`Hasp.Typecheck`, `Hasp.Types`)**: Computes the algebraic grammar type `(Null, First, FLast)` by fixed-point iteration, rejecting left recursion, ambiguous alternatives, and non-separable sequences or loops.
3. **DGNF Normalization (`Hasp.DGNF`)**: Rewrites checked grammars into Deterministic Greibach Normal Form so every nonterminal begins with a deterministic terminal dispatch and every left fold becomes a first-class tail loop.
4. **Lexer Canonicalization (`Hasp.Regex`, `Hasp.Lexer`)**: Compiles UTF-8 character and range regexes over 256-bit byte sets, rejects nullable rules, and makes prioritized rules pairwise disjoint via character-class partitioning.
5. **Lexer–Parser Fusion (`Hasp.Fusion`)**: Substitutes canonicalized token regexes directly into each nonterminal and loop, erasing token constructors while preserving longest-match semantics across prefix conflicts.
6. **Staged Code Generation (`Hasp.Codegen.Fused`, `Hasp.Backend`)**: Memoizes reachable Brzozowski-derivative DFA states and emits mutually recursive unboxed functions specialized to the chosen input backend.

### Optimizations Extending `asp` and `flap`

#### 1. Specialized Unboxed Return Representations
- **Context**: In GHC, returning a generic unboxed tuple `(# Int#, Int#, a #)` still boxes primitive values like `Int` on the heap across recursive calls, triggering STG heap checks on every recursion (for example, `dyck` originally allocated 242 KB and `sexp` allocated 100 KB just boxing `Int` return values).
- **Approach**: At compile time, `hasp` propagates scalar return types (`()`, `Int`, `Bool`) through semantic actions and identifies nonterminals whose return values are discarded by all callers. Code generation emits concrete 2-register `(# Int#, Int# #)` tuples for unit/discarded nonterminals and 3-register `(# Int#, Int#, Int# #)` tuples for `Int`/`Bool`, using `0#` as the success sentinel.
- **Impact**: Eliminates virtually all heap allocation on recursive parsers (`dyck`: 242 KB → 32 B, **+21.5%** faster; `prom`: 40 KB → 32 B, **+15.7%**; `http`: 16 KB → 480 B, **+14.5%**; `sexp`: 100 KB → 32 B).

#### 2. Generic Compile-Time Byte-Set Predicate Synthesis
- **Context**: Fused DFA states frequently branch on multi-range ASCII character classes such as letters, identifiers, hex digits, or whitespace. Naive range chains emit multiple branches per byte, while lookup tables incur memory loads even for narrow sets.
- **Approach**: Every character-class transition is compiled through a cost-ordered synthesizer that selects the cheapest exact test: single-byte equality, a single range check, generalized power-of-two `OR`-mask range folding (`(b | mask) ∈ [lo', hi']`, automatically handling `[A-Za-z]`, `[A-Fa-f]`, `[eE]`, etc.), a single-register 64-bit bitmask when the byte span is `< 64`, or a static 256-byte `.rodata` lookup table.
- **Impact**: **+18.4%** geomean from `.rodata` LUTs plus an additional **+3.7%** geomean (**+32.1%** on `sexp`, **+6.9%** on `toml`) from generalized `OR`-range and 64-bit register bitmasks.

#### 3. Hybrid SWAR and Runtime-Dispatched AVX2/SSE2 Bulk Scanning
- **Context**: Byte-at-a-time DFA loops bottleneck on long lexemes—quoted strings, HTTP header values, CSV fields, comments, and multi-character identifiers—which dominate throughput in real-world formats.
- **Approach**: Codegen automatically detects two classes of DFA self-loops:
  - *Stop-byte loops* (1–4 terminating bytes, e.g. `[^\r\n]*`, `[^,"\r\n]+`): checks the first 8 bytes inline in Haskell via 64-bit SWAR (avoiding FFI call overhead on short tokens), then hands longer runs to a 32-byte/iteration AVX2 `vpcmpeqb` kernel with SSE2 and scalar fallbacks selected at startup.
  - *Positive ASCII loops* (multi-range subsets of ASCII, e.g. HTTP header names, Prometheus metrics, PGN moves): packs any ASCII subset into an exact 16-byte low-nibble bitmask table scanned 32 bytes at a time via AVX2 `vpshufb`.
- **Impact**: **+10.7%** geomean from 64-bit SWAR alone, plus another **+10.3%** geomean from AVX2/SSE2 (`http` **+32.4%** to 3.3 GB/s, `pgn` **+29.5%**, `prom` **+28.3%**, `sexp` **+11.5%**).

#### 4. Accumulator-Free Inline Skip Loops
- **Context**: Skipping whitespace or comments between tokens inside a tight fold loop requires either a non-tail call to a shared skip state (pushing and popping the loop accumulator) or threading the accumulator through skip states (which prevents GHC from unboxing the accumulator).
- **Approach**: Single-class skip loops inline directly at the transition site as small, accumulator-free local loops—or as bulk SWAR/AVX2 scans for line comments—jumping straight back to the entry state as a tail call.
- **Impact**: Eliminates skip call frames while keeping loop accumulators unboxed in registers (**+8.2%** on `prom`, **+6.5%** on `pgn`, **+3.4%** on `ppm`).

#### 5. Multi-Byte Literal Prefix Matching & Unrolled Integer Scanning
- **Context**: Fixed multi-byte tokens (`HTTP/1.`, `true`, `false`, `\r\n`) generate chains of single-byte DFA states, and numeric formats (`ppm`) spend most of their time scanning short base-10 integers.
- **Approach**: Consecutive 2–8 byte literal transitions collapse into a single unaligned `Word16#`/`Word32#` (or overlapping 4-byte) comparison. Unsigned integer tokens (`emitInt`) bypass slicing altogether with a 3-digit unrolled base-10 scanner.
- **Impact**: Cuts generated DFA states by 22–28% on `json`, `http`, and `pgn`, and speeds up integer-heavy `ppm` parsing by **+11.9%**.

#### 6. First-Class $O(1)$-Stack Loops & Dead-Payload Elimination
- **Context**: Standard right-recursive Kleene star builds $O(n)$ call stacks and intermediate lists, and lexers often slice substrings that the parser immediately discards.
- **Approach**: `manyFoldL`, `sepByFoldL`, and `chainl1` compile directly to tail-recursive unboxed accumulator loops in DGNF, and symbolic semantic-action analysis elides token slicing whenever downstream actions ignore the payload.
- **Impact**: Keeps memory usage constant ($O(1)$ stack and ~32–104 B heap on streaming workloads) and removes unnecessary `ByteString` slicing overhead.

---

## Development

The project uses Nix flakes (`flake.nix`) with `nix-direnv` (`.envrc`) and Cabal 3.4 (`GHC2021`).

```bash
# Enter the dev shell (or let direnv load automatically)
nix develop

# Build library, executable, test suite, and benchmarks
cabal build all

# Run the interactive showcase / CLI / GHCi playground
cabal run hasp
cabal run hasp -- arith "1 + 2 * (3 + 4)"
cabal run hasp -- arith
cabal repl exe:hasp

# Run the test suite
cabal test

# Cross-check all 10 benchmark grammars across parsers
cabal bench --benchmark-options=--verify

# Print compile-time IR and DFA state counts
cabal bench --benchmark-options=--stats

# Run Criterion benchmarks
cabal bench

# Full Nix build and test check
nix flake check
```
