# hasp

**hasp** is a typed algebraic parser combinator library for Haskell that statically rejects ambiguity and left-recursion at compile time, fuses the lexer and parser into a single token-free deterministic state machine, and compiles via typed Template Haskell (`Code Q`) into zero-allocation unboxed Haskell parsers guaranteed to run in $O(n)$ linear time.

It implements the typed grammar calculus and lexer–parser fusion compiler from:

- Krishnaswami & Yallop (PLDI 2019), [*A Typed, Algebraic Approach to Parsing*](https://www.cl.cam.ac.uk/~jdy22/papers/a-typed-algebraic-approach-to-parsing.pdf) (`asp`)
- Yallop, Xie & Krishnaswami (PLDI 2023), [*flap: A Deterministic Parser with Fused Lexing*](https://xnning.github.io/papers/pldi23flap.pdf) (`flap`)

## Highlights

- **Static unambiguity & linear-time guarantees**: Grammars are typechecked in the `asp`/`flap` type system (guardedness, `First`/`FLast` apartness and separability) at compile time—invalid, ambiguous, or left-recursive grammars fail to compile with structured diagnostics.
- **Brzozowski-derivative lexing & lexer–parser fusion**: Regular expressions over 256-bit `ByteSet`s (with UTF-8 scalar/range compilation and ACI normalization) are canonicalized into pairwise-disjoint longest-match rules and fused with the Deterministic Greibach Normal Form (DGNF) grammar. Intermediate tokens are **completely erased** (verified via `inspection-testing` GHC Core proofs).
- **Zero-allocation Template Haskell staging**: Uses typed `Code Q` with Stage-0 return representation specialization (`RetKind`: 2-register `(# Int#, Int# #)` for `()`/value-discarded NTs and 3-register `(# Int#, Int#, Int# #)` for `Int`/`Bool`—zero heap boxing across recursive calls), a generic compile-time `ByteSetPred` synthesizer (power-of-two `OR`-range folding, 64-bit register bitmasks, static 256-byte `.rodata` LUTs), portable runtime-dispatched AVX2/SSE2 hybrid `scanUntil{1..4}` and exact 16-byte `vpshufb` ASCII nibble-LUT scanners, inline accumulator-free skip loops, unaligned multi-byte literal prefix matching (`2..8` bytes), 3-digit unrolled `scanUInt`, dead-payload elimination, and $O(1)$-stack tail loops (`manyFoldL`, `sepByFoldL`, `chainl1`).
- **Low-boilerplate plain `Enum` tokens**: When tokens carry no typed payload, define a plain `Enum` ADT (`deriving (Eq, Ord, Enum, Bounded, Show)`) and use `EnumLexer`, `EnumGrammar`, `emitEnum`, and `enumTok`—no GADT or `$(deriveToken ...)` required (`UnitTok` is erased completely at compile time).
- **Generic zero-copy input backends**: Stage-1 `HasInputBackend` compiles specialized zero-copy parsers for strict `ByteString` (`Addr#`), `Text` (`text >= 2.0` UTF-8 `ByteArray#`), `ShortByteString` (`ByteArray#`), and `String`.
- **Cold-path structured error diagnostics**: `ParseError` computes UTF-8-aware line/column positions, expected token/label sets (`<?>`), and `megaparsec`-style caret snippets strictly on the cold error path with zero hot-path overhead.

## Quick Start

### 1. Define Token Tags, Lexer, and Grammar (Stage 1 Module)

Because Template Haskell splices run in a separate module from the definitions they reference, put your token type, lexer, and grammar in one module (e.g. `MyGrammar.hs`):

```haskell
{-# LANGUAGE TemplateHaskell #-}

module MyGrammar where

import Data.ByteString (ByteString)
import Hasp
import qualified Hasp.Lexer as L
import qualified Hasp.Regex as R

-- GADT token tags (erased completely during fused compilation)
data ArithTok a where
  TInt   :: ArithTok Int
  TPlus  :: ArithTok ()
  TMinus :: ArithTok ()
  TMul   :: ArithTok ()
  TLP    :: ArithTok ()
  TRP    :: ArithTok ()

$(deriveToken ''ArithTok)

arithLexer :: StagedLexer ByteString ArithTok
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
      term = chainl1 atom (tok TMul $>> [||(*)||])
      addOp = (tok TPlus $>> [||(+)||]) <|> (tok TMinus $>> [||(-)||])
   in chainl1 term addOp
```

Both applicative (`<$$>` / `<@@>`) and monoidal (`>>>` / `==>`) semantic-action styles are supported, along with mutual recursion (`fix2`, `fix3`), internal sharing (`share`), and $O(1)$-stack folds (`manyFoldL`, `sepByFoldL`, `countMany`, `skipMany`, `chainl1`).

For grammars whose tokens carry unit payloads (no typed token values), you can skip GADTs and `$(deriveToken ...)` entirely with a plain Haskell `Enum` ADT:

```haskell
data BracketTok = BOpen | BClose | BComma | BItem
  deriving (Eq, Ord, Enum, Bounded, Show)

bracketLexer :: EnumLexer ByteString BracketTok
bracketLexer = L.lexer
  [ R.plus R.space     L.==> L.skip
  , R.char '['         L.==> L.emitEnum BOpen
  , R.char ']'         L.==> L.emitEnum BClose
  , R.char ','         L.==> L.emitEnum BComma
  , R.plus R.alphaNum  L.==> L.emitEnum BItem
  ]

bracketGrammar :: EnumGrammar BracketTok Int
bracketGrammar =
  between (enumTok BOpen) (enumTok BClose)
    (sepByFoldL [||(+)||] [||0||] (enumTok BItem $>> [||1||]) (enumTok BComma))
```

### 2. Splice & Run the Compiled Parser (Stage 2 Module)

```haskell
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnboxedTuples #-}

module Main where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Hasp
import MyGrammar

parseArith :: ByteString -> Either ParseError Int
parseArith = $$(compileParser arithLexer arithGrammar)

main :: IO ()
main = do
  let input = BS8.pack "1 + 2 * (3 + 4)"
  case parseArith input of
    Right n  -> print n -- 15
    Left err -> putStrLn (prettyParseError input err)
```

To compile for zero-copy `Text`, `ShortByteString`, or `String`, simply change the lexer's input type parameter (`StagedLexer Text ArithTok`) and the function signature (`Text -> Either ParseError Int`)—`compileParser` resolves `HasInputBackend` at compile time.

### Compile-Time Error Rejection

An ambiguous or left-recursive grammar fails to compile at splice time:

```haskell
badLeftRec :: StagedGrammar ArithTok Int
badLeftRec = fix $ \p -> ([||(+)||] <$$> p <@@> (tok TPlus *>> tok TInt)) <|> tok TInt
-- Compile-time error:
--   Type error: unguarded recursive variable (left recursion)
```

### Runtime Error Diagnostics

On malformed input, `prettyParseError` renders `megaparsec`-style diagnostics (with horizontal windowing for long single-line inputs):

```text
<input>:1:10:
  |
1 | 1 + 2 * ()
  |          ^
unexpected ')'
expecting integer or '('
```

## Compilation Pipeline

```text
HOAS Grammar (StagedGrammar)        Surface Lexer (StagedLexer)
          │                                     │
          ▼                                     ▼
  De Bruijn AST (Hasp.Grammar)       Canonicalizer (Hasp.Lexer)
          │                         [rejects nullable; disjoint rules]
          ▼                                     │
  Static Typechecker (Hasp.Typecheck)           │
  [guardedness, apartness, separability]        │
          │                                     │
          ▼                                     │
  DGNF Normalization (Hasp.DGNF)                │
  [flap §3 + Definition 2 validator]            │
          │                                     │
          └──────────────┬──────────────────────┘
                         ▼
         Lexer–Parser Fusion (Hasp.Fusion)
         [token-free DFA productions + prefix-conflict soundness]
                         │
                         ▼
      Typed Template Haskell Codegen (Hasp.Codegen.Fused)
      [RetKind unboxed returns, ByteSetPred, SWAR+AVX2 scanUntil & vpshufb LUT, inline skips, fast-lit, scanUInt]
```

## Benchmarks

Measured on a dedicated AWS EC2 `c7i.xlarge` instance (Intel Xeon Platinum 8488C Sapphire Rapids, pinned to isolated core via `taskset -c 2`, GHC 9.12.4, `-O2`, Criterion `--regress allocated:iters`) across **10 real-world grammars** (the 7 `flap` §6 benchmarks plus pipelined HTTP/1.1, TOML config, and Prometheus exposition format). All Haskell parsers are cross-checked for 100% identical outputs via `cabal bench --benchmark-options=--verify`.

### Throughput & Latency vs. Haskell Parsing Libraries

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

`hasp-fused` outperforms `flatparse` on **all 10 of 10 benchmarks** (1.37× to 4.37× faster) and beats `hasp-unfused` by **2.5× to 17.6×**, with **32–104 bytes** total heap allocation on 8 of 10 grammars (`dyck`, `sexp`, `json`, `prom`, `pgn`, `ppm`, `toml`).

### Cross-Language Comparison (Same `c7i.xlarge` Host & Corpora)

| Benchmark | `hasp-fused` (Haskell) | `ocaml-flap` (MetaOCaml) | Rust SoTA | C / C++ SoTA |
|---|---:|---:|---:|---:|
| **http** (439 KB) | **3,306 MB/s** (132.9 μs, 480 B alloc) | — | `httparse` SIMD: 2,763 MB/s (159 μs) | `c-memchr`: 3,604 MB/s (122 μs) |
| **json** (78 KB) | **1,581 MB/s** (49.3 μs, 32 B alloc) | 786 MB/s (99.3 μs) | `serde_json`: 942 MB/s (82.8 μs) | `simdjson`: 1,582 MB/s (49.3 μs); `yyjson`: 682 MB/s |
| **csv** (624 KB) | **1,446 MB/s** (431.5 μs) | 493 MB/s (1,267 μs) | `rust-csv`: 871 MB/s; `paguroidea`: 491 MB/s | `c-memchr`: 1,521 MB/s (410 μs) |
| **pgn** (256 KB) | **695 MB/s** (368.2 μs, 57 B alloc) | 190 MB/s (1,351 μs) | — | — |
| **ppm** (269 KB) | **629 MB/s** (427.3 μs, 90 B alloc) | 81 MB/s (3,335 μs) | `winnow`: 539 MB/s (499 μs) | `c-scalar`: 803 MB/s (335 μs) |
| **sexp** (262 KB) | **477 MB/s** (550.0 μs, 32 B alloc) | 135 MB/s (1,944 μs) | `winnow`: 338 MB/s (775 μs) | `c-scalar`: 266 MB/s (984 μs) |
| **dyck** (30 KB) | **231 MB/s** (131.0 μs, 32 B alloc) | — | `winnow`: 232 MB/s (131 μs) | `c-scalar`: 449 MB/s (67.4 μs) |
| **arith** (262 KB) | **156 MB/s** (1,680 μs) | 66 MB/s (3,950 μs) | — | — |

### Linear $O(n)$ Scaling (`hasp-fused`, `c7i.xlarge`)

| Grammar | 1× | 2× | 4× | 8× |
|---|---:|---:|---:|---:|
| **sexp** (256 KB → 2 MB) | 1.02 ms | 2.06 ms (2.02×) | 4.16 ms (4.07×) | 8.32 ms (8.14×) |
| **pgn** (125 KB → 1 MB) | 257 μs | 525 μs (2.04×) | 1.05 ms (4.10×) | 2.10 ms (8.17×) |
| **json** (20 → 160 msgs) | 12.7 μs | 26.2 μs (2.05×) | 52.2 μs (4.10×) | 105.3 μs (8.26×) |

### Compile-Time IR & Fused DFA State Counts

| Grammar | DGNF NTs | Loops | Fused Prods | Generated DFA States |
|---|---:|---:|---:|---:|
| `dyck` | 4 | 0 | 7 | 4 |
| `sexp` | 3 | 1 | 13 | 7 |
| `ppm` | 5 | 1 | 14 | 7 |
| `csv` | 4 | 2 | 13 | 18 |
| `pgn` | 8 | 2 | 32 | 27 |
| `prom` | 9 | 2 | 28 | 31 |
| `toml` | 10 | 3 | 43 | 81 |
| `http` | 6 | 2 | 12 | 86 |
| `json` | 9 | 3 | 60 | 109 |
| `arith` | 16 | 3 | 76 | 190 |

## Development

The project uses Nix flakes (`flake.nix`) with `nix-direnv` (`.envrc`) and modern Cabal (`cabal-version: 3.4`, `GHC2021`).

```bash
# Enter dev shell (or let direnv load automatically)
nix develop

# Build everything (library, executable, tests, benchmarks)
cabal build all

# Run interactive playground showcase / CLI / GHCi REPL
cabal run hasp
cabal run hasp -- arith "1 + 2 * (3 + 4)"
cabal run hasp -- arith                  # interactive prompt
cabal repl exe:hasp                      # GHCi with parseTest, inspectGrammar, showGenerated

# Run all unit, QuickCheck property, compile-time TH failure, and GHC Core inspection tests
cabal test

# Cross-check all 10 benchmark grammars against all baseline libraries
cabal bench --benchmark-options=--verify

# Print compile-time IR and DFA state counts
cabal bench --benchmark-options=--stats

# Run Criterion benchmarks
cabal bench

# Full reproducible Nix build & test check
nix flake check
```
