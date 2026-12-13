# hasp

**hasp** is a typed algebraic parser combinator library for Haskell. You write modular regular-expression lexers and context-free grammars using familiar combinators; at compile time, `hasp` statically checks your grammar for unambiguity and guardedness, fuses the lexer and parser into a single token-free deterministic state machine, and compiles it via typed Template Haskell (`Code Q`) into unboxed, zero-backtracking code guaranteed to run in $O(n)$ linear time.

Because lexing, tokenization, and combinator dispatch are eliminated at compile time, `hasp` achieves **multi-GB/s throughput** (up to **3.3 GB/s** on HTTP/1.1 and **1.58 GB/s** on JSON) with near-zero heap allocation—outperforming `flatparse` across every benchmark and matching or beating production C/C++ and Rust parsers such as `simdjson`, `httparse`, `serde_json`, `rust-csv`, and `winnow`.

`hasp` implements and extends the typed grammar calculus and lexer–parser fusion compiler from:

- Neelakantan R. Krishnaswami and Jeremy Yallop (PLDI 2019), [*A Typed, Algebraic Approach to Parsing*](https://www.cl.cam.ac.uk/~jdy22/papers/a-typed-algebraic-approach-to-parsing.pdf) (`asp`)
- Jeremy Yallop, Ningning Xie, and Neel Krishnaswami (PLDI 2023), [*flap: A Deterministic Parser with Fused Lexing*](https://xnning.github.io/papers/pldi23flap.pdf) (`flap`)

---

## Highlights

- **Static unambiguity & guaranteed $O(n)$ linear time**: Grammars are checked by a context-free type system before code generation. Ambiguity, left recursion, nullable loops, and lookahead conflicts are rejected as compile-time type errors—eliminating silent grammar bugs and pathological backtracking.
- **Zero-overhead lexer–parser fusion**: Lexing and parsing stay cleanly separated in your source code, yet are fused into a single deterministic automaton at compile time. Intermediate tokens and token streams are erased completely (verified by GHC Core `inspection-testing` proofs).
- **C/Rust-class performance from declarative combinators**: Compiled parsers run in tight, unboxed register loops with SIMD/SWAR bulk scanning, achieving 1.4×–4.4× speedups over `flatparse` and rivaling hand-tuned C/C++ and Rust parsers while allocating only ~32–104 bytes on streaming workloads.
- **Zero-copy generic inputs**: Write a lexer and grammar once and compile specialized zero-copy parsers for strict `ByteString`, `Text` (UTF-8), `ShortByteString`, or `String`.
- **Rich error diagnostics with zero hot-path overhead**: `ParseError` computes UTF-8-aware line/column locations, expected-token sets (`<?>`), and caret-annotated source snippets strictly on the cold failure path.

---

## Quick Start

### 1. Define a Lexer and Grammar (Stage 1 Module)

Because Template Haskell splices run in a separate module from the definitions they compile, place your token type, lexer, and grammar in one module (e.g. `ArithGrammar.hs`):

```haskell
{-# LANGUAGE TemplateHaskell #-}

module ArithGrammar where

import Data.ByteString (ByteString)
import Hasp
import qualified Hasp.Lexer as L
import qualified Hasp.Regex as R

-- Token tags (completely erased by lexer–parser fusion)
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

> **Tip**: If none of your tokens carry typed payloads (all unit tokens), you can skip the GADT and `$(deriveToken ...)` and use a plain `Enum` ADT with `EnumLexer`, `EnumGrammar`, `L.emitEnum`, and `enumTok`.

### 2. Compile & Run the Parser (Stage 2 Module)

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

Running on `badInput` prints:

```text
<input>:1:10:
  |
1 | 1 + 2 * ()
  |          ^
unexpected ')'
expecting integer or '('
```

Switching to zero-copy `Text` or `ShortByteString` only requires changing the input type parameter on the lexer (`L.StagedLexer Text ArithTok`) and the spliced function signature (`Text -> Either ParseError Int`).

### How `hasp` Compares to Traditional Parser Combinators (`megaparsec`)

Below is the same arithmetic parser written in `megaparsec` alongside `hasp`:

```haskell
-- megaparsec (runtime monadic combinators)        | -- hasp (compile-time typed algebraic combinators)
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
expr = chainl1 term                                | -- Spliced once at compile time:
  ((symbol "+" $> (+)) <|> (symbol "-" $> (-)))    | parseArith = $$(compileParser arithLexer arithGrammar)
```

| Aspect | `megaparsec` / `attoparsec` / `parsec` | `hasp` |
|---|---|---|
| **Combinators** | `<\|>`, `<$>`, `<*>`, `between`, `chainl1`, `<?>` | Same core combinators (`<\|>`, `<$$>`, `<@@>`, `between`, `chainl1`, `<?>`, plus `manyFoldL` / `sepByFoldL`) |
| **Recursion** | Ordinary Haskell recursion (`expr` calls `expr`) | Explicit `fix` / `fix2` / `fix3` so the compiler can inspect and typecheck cycles statically |
| **Semantic actions** | Ordinary Haskell functions (`(*)`, `(+)`) | Typed Template Haskell quotes (`[||(*)||]`, `[||(+)||]`) so actions inline directly into generated loops |
| **Whitespace & lexing** | Manual `lexeme` / `symbol` wrappers threaded through the grammar | Separate declarative regex lexer, fused directly into parser states with zero token allocation |
| **Ambiguity & left recursion** | Silent shadowing, infinite loop, or exponential backtracking via `try` | **Compile-time type error** (e.g., `Type error: unguarded recursive variable (left recursion)`) |
| **Execution model** | Interpreted combinator closures with backtracking | Single-pass fused deterministic state machine guaranteed to run in $O(n)$ time |

---

## Benchmarks

Benchmarks span **10 real-world grammars** (the 7 `flap` PLDI '23 suites—`dyck`, `sexp`, `json`, `ppm`, `csv`, `arith`, `pgn`—plus pipelined HTTP/1.1, TOML config, and Prometheus exposition format).

### Throughput & Latency vs. Haskell Libraries

| Benchmark | Input | `hasp-fused` | `hasp-unfused` | `flatparse` | `attoparsec` | `megaparsec` | `parsec` | `alex+happy` |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| **http** | 439 KB | **132.9 μs** (3,306 MB/s) | 884 μs (6.7×) | 404 μs (3.0×) | 893 μs | 985 μs | — | — |
| **prom** | 394 KB | **236.9 μs** (1,664 MB/s) | 2,337 μs (9.9×) | 548 μs (2.3×) | 2,545 μs | 1,610 μs | — | — |
| **json** | 78 KB | **49.3 μs** (1,581 MB/s) | 121 μs (2.5×) | 103 μs (2.1×) | 429 μs | 193 μs | 2,490 μs | 2,179 μs |
| **csv** | 624 KB | **431.5 μs** (1,446 MB/s) | 3,847 μs (8.9×) | 620 μs (1.4×) | 2,576 μs | 1,279 μs | 22,002 μs | — |
| **toml** | 268 KB | **264.3 μs** (1,013 MB/s) | 2,149 μs (8.1×) | 479 μs (1.8×) | 1,960 μs | 3,455 μs | — | — |
| **pgn** | 256 KB | **368.2 μs** (695 MB/s) | 2,947 μs (8.0×) | 1,310 μs (3.6×) | 3,423 μs | 15,851 μs | — | — |
| **ppm** | 269 KB | **427.3 μs** (629 MB/s) | 7,532 μs (17.6×) | 677 μs (1.6×) | 3,418 μs | 3,197 μs | 19,520 μs | — |
| **sexp** | 262 KB | **550.0 μs** (477 MB/s) | 2,991 μs (5.4×) | 2,404 μs (4.4×) | 3,527 μs | 3,015 μs | 13,928 μs | 13,106 μs |
| **dyck** | 30 KB | **131.0 μs** (231 MB/s) | 1,529 μs (11.7×) | 179 μs (1.4×) | 649 μs | 350 μs | 2,268 μs | — |
| **arith** | 262 KB | **1,680 μs** (156 MB/s) | 10,787 μs (6.4×) | 2,645 μs (1.6×) | 10,493 μs | 9,702 μs | — | — |

- **1.36×–4.37× faster than `flatparse`** on all 10 benchmarks, **2.5×–17.6× faster than `hasp-unfused`**, **5×–11× faster than `attoparsec`**, and **24×–44× faster than `alex+happy`**.
- Total heap allocation is **32–104 bytes** across 7 of 10 grammars (`dyck`, `sexp`, `json`, `prom`, `pgn`, `ppm`, `toml`) and **480 bytes** on `http`.

### Cross-Language Comparison (C/C++, Rust, MetaOCaml)

| Benchmark | `hasp-fused` (Haskell) | `ocaml-flap` (MetaOCaml) | Rust SoTA | C / C++ SoTA |
|---|---:|---:|---:|---:|
| **http** (439 KB) | **3,306 MB/s** (132.9 μs) | — | `httparse` SIMD: 2,763 MB/s (159 μs) | `c-memchr`: 3,604 MB/s (122 μs) |
| **json** (78 KB) | **1,581 MB/s** (49.3 μs) | 786 MB/s (99.3 μs) | `serde_json`: 942 MB/s (82.8 μs) | `simdjson`: 1,582 MB/s (49.3 μs); `yyjson`: 682 MB/s |
| **csv** (624 KB) | **1,446 MB/s** (431.5 μs) | 493 MB/s (1,267 μs) | `rust-csv`: 871 MB/s; `paguroidea`: 491 MB/s | `c-memchr`: 1,521 MB/s (410 μs) |
| **pgn** (256 KB) | **695 MB/s** (368.2 μs) | 190 MB/s (1,351 μs) | — | — |
| **ppm** (269 KB) | **629 MB/s** (427.3 μs) | 81 MB/s (3,335 μs) | `winnow`: 539 MB/s (499 μs) | `c-scalar`: 803 MB/s (335 μs) |
| **sexp** (262 KB) | **477 MB/s** (550.0 μs) | 135 MB/s (1,944 μs) | `winnow`: 338 MB/s (775 μs) | `c-scalar`: 266 MB/s (984 μs) |
| **dyck** (30 KB) | **231 MB/s** (131.0 μs) | — | `winnow`: 232 MB/s (131 μs) | `c-scalar`: 449 MB/s (67.4 μs) |
| **arith** (262 KB) | **156 MB/s** (1,680 μs) | 66 MB/s (3,950 μs) | — | — |

*Note*: `hasp-fused` fuses validation and streaming folds directly (matching the `flap` §6 methodology), whereas `simdjson`, `yyjson`, and `paguroidea` materialize an indexed tape/DOM/AST. All other baselines (`serde_json`, `rust-csv`, `httparse`, `winnow`, and the C harnesses) run streaming equivalents.

---

## Architecture

### Compilation Pipeline

```text
HOAS Grammar (Hasp.Hoas)              Surface Lexer (Hasp.Lexer)
          │                                       │
          ▼                                       ▼
  De Bruijn AST (Hasp.Grammar)         Canonicalizer (Hasp.Lexer)
          │                            [rejects nullable; disjoint rules]
          ▼                                       │
  Static Typechecker (Hasp.Typecheck)             │
  [guardedness, apartness, separability]          │
          │                                       │
          ▼                                       │
  DGNF Normalization (Hasp.DGNF)                  │
  [flap §3 + Definition 2 validator]              │
          │                                       │
          └──────────────┬────────────────────────┘
                         ▼
         Lexer–Parser Fusion (Hasp.Fusion)
         [token-free DFA productions + prefix-conflict soundness]
                         │
                         ▼
      Typed Template Haskell Codegen (Hasp.Codegen.Fused)
      [unboxed RetKind returns, ByteSetPred, SWAR/AVX2 scanners, fast-lit, scanUInt]
```

1. **HOAS to De Bruijn AST (`Hasp.Hoas`, `Hasp.Grammar`)**: User-facing HOAS combinators (with explicit `fix`, `share`, and `FoldL` loops) convert into an intrinsically typed de Bruijn grammar AST parameterized over `StagedAct` (symbolic `Code Q` semantic actions) or `(->)` (unstaged interpretation).
2. **Static Grammar Typechecking (`Hasp.Typecheck`, `Hasp.Types`)**: Computes the algebraic grammar type `(Null, First, FLast)` for every sub-expression via fixed-point iteration, enforcing guardedness of recursive variables, `First`-apartness on `<|>`, and `FLast`/`First` separability on sequencing and loops.
3. **DGNF Normalization (`Hasp.DGNF`)**: Converts checked grammars into Deterministic Greibach Normal Form (`flap` §3), where every nonterminal starts with a deterministic terminal dispatch and every `FoldL` compiles to a first-class tail-recursive loop node.
4. **Brzozowski-Derivative Lexer Canonicalization (`Hasp.Regex`, `Hasp.Lexer`)**: Compiles UTF-8 character/range regular expressions over 256-bit `ByteSet`s, rejects nullable rules, and transforms prioritized rules into pairwise-disjoint longest-match regular expressions using Owens et al. character-class partitioning and ACI normalization.
5. **Lexer–Parser Fusion (`Hasp.Fusion`)**: Inlines the canonicalized lexer regexes directly into each DGNF nonterminal and loop (`flap` §4), erasing token types while preserving longest-match semantics via explicit prefix-conflict rejection states when needed.
6. **Staged Code Generation (`Hasp.Codegen.Fused`, `Hasp.Backend`, `Hasp.Runtime`)**: Memoizes reachable Brzozowski-derivative DFA states per nonterminal/loop and emits mutually recursive unboxed Haskell functions over the chosen zero-copy `InputBackend`.

### Optimizations Extending `asp` / `flap`

Beyond the baseline `flap` compiler, `hasp` introduces several compile-time and codegen optimizations empirically validated via ablation:

- **Stage-0 Return-Representation Unboxing (`RetKind`)**: Tracks known scalar return types (`()`, `Int`, `Bool`) through `StagedAct` and computes value-discarded nonterminals by fixed-point reachability. Rather than returning boxed values inside a generic tuple, Stage 0 emits specialized 2-register `(# Int#, Int# #)` and 3-register `(# Int#, Int#, Int# #)` unboxed tuples with a `0#` success sentinel—eliminating heap boxing and STG heap checks across recursive calls (e.g. `dyck` drops from 242 KB to 32 B; `sexp` from 100 KB to 32 B).
- **Generic Compile-Time `ByteSetPred` Synthesizer**: Compiles arbitrary 256-bit character-class transitions into the cheapest exact predicate: equality, contiguous range, generalized power-of-two `OR`-mask range folding (`(b | mask) ∈ [lo', hi']`, subsuming `[A-Za-z]`, `[A-Fa-f]`, `[eE]`, etc.), single-register 64-bit bitmasks for sets spanning `< 64` bytes (zero memory loads), or static 256-byte `.rodata` lookup tables.
- **Hybrid SWAR + Runtime-Dispatched AVX2/SSE2 Bulk Scanning**:
  - *Stop-byte self-loops* (e.g. strings, header values, CSV fields, line comments with 1–4 stop bytes): runs an inline 8-byte 64-bit SWAR check first (zero FFI overhead on short tokens ≤ 8 B), seamlessly handing longer runs to a 32-byte/iter AVX2 `vpcmpeqb` kernel (`cbits/hasp_simd.c`, with SSE2 and portable fallbacks via runtime CPU detection).
  - *Positive ASCII self-loops* (e.g. HTTP header names, Prometheus metric names, TOML keys, PGN moves, S-expression atoms): compiles any multi-range ASCII `ByteSet` into an exact 16-byte low-nibble bitmask table scanned 32 bytes at a time via AVX2 `vpshufb`.
- **Accumulator-Free Inline Skip Loops**: Single-class skip transitions (`RStar (RSet bs)`) inline as accumulator-free local `joinrec` loops (or SWAR/AVX2 scans for `#...\n` comments), eliminating non-tail skip call frames while preserving GHC Worker/Wrapper unboxing of loop accumulators (`PpmAcc`, `PgnTally`, `Int`).
- **Multi-Byte Unaligned Literal Prefix Matching & Unrolled `scanUInt`**: Consecutive single-byte literal states (2–8 bytes, e.g. `HTTP/1.`, `true`, `false`, `\r\n`) collapse into single unaligned `Word16#`/`Word32#` (or overlapping 4-byte) comparisons, reducing DFA state counts by 22–28%; `emitInt` tokens bypass slicing with a 3-digit unrolled base-10 integer scanner.
- **First-Class $O(1)$-Stack `FoldL` Loops & Dead-Payload Elimination**: `manyFoldL`, `sepByFoldL`, and `chainl1` lower directly into tail-recursive unboxed accumulator loops, and symbolic `StagedAct` analysis statically elides token slicing whenever downstream actions ignore a token's payload.

---

## Development

The repository uses Nix flakes (`flake.nix`) with `nix-direnv` (`.envrc`) and Cabal 3.4 (`GHC2021`).

```bash
# Enter the dev shell (or let direnv load automatically)
nix develop

# Build library, executable, test suite, and benchmarks
cabal build all

# Run the interactive showcase / CLI / GHCi playground
cabal run hasp
cabal run hasp -- arith "1 + 2 * (3 + 4)"
cabal run hasp -- arith                  # interactive prompt
cabal repl exe:hasp                      # GHCi with parseTest, inspectGrammar, showGenerated

# Run all unit, QuickCheck, compile-time rejection, and GHC Core inspection tests
cabal test

# Cross-check all 10 benchmark grammars against all baseline libraries
cabal bench --benchmark-options=--verify

# Print compile-time DGNF & fused DFA state metrics
cabal bench --benchmark-options=--stats

# Run Criterion benchmarks
cabal bench

# Full reproducible Nix build & test check
nix flake check
```
