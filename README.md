# hasp

**hasp** is a typed algebraic parser combinator library for Haskell that statically rejects ambiguity and left-recursion at compile time, fuses the lexer and parser into a single token-free deterministic state machine, and compiles via typed Template Haskell (`Code Q`) into zero-allocation unboxed Haskell parsers guaranteed to run in $O(n)$ linear time.

It implements the typed grammar calculus and lexer–parser fusion compiler from:

- Krishnaswami & Yallop (PLDI 2019), [*A Typed, Algebraic Approach to Parsing*](https://www.cl.cam.ac.uk/~jdy22/papers/a-typed-algebraic-approach-to-parsing.pdf) (`asp`)
- Yallop, Xie & Krishnaswami (PLDI 2023), [*flap: A Deterministic Parser with Fused Lexing*](https://xnning.github.io/papers/pldi23flap.pdf) (`flap`)

## Highlights

- **Static unambiguity & linear-time guarantees**: Grammars are typechecked in the `asp`/`flap` type system (guardedness, `First`/`FLast` apartness and separability) at compile time—invalid, ambiguous, or left-recursive grammars fail to compile with structured diagnostics.
- **Brzozowski-derivative lexing & lexer–parser fusion**: Regular expressions over 256-bit `ByteSet`s (with UTF-8 scalar/range compilation and ACI normalization) are canonicalized into pairwise-disjoint longest-match rules and fused with the Deterministic Greibach Normal Form (DGNF) grammar. Intermediate tokens are **completely erased** (verified via `inspection-testing` GHC Core proofs).
- **Zero-allocation Template Haskell staging**: Uses typed `Code Q` over unboxed `ParseRes# a = (# (# Int#, Int# #) | (# a, Int# #) #)` return tuples, shared pure-skip DFA states, single-pass unsigned integer scanning (`scanUInt`), hybrid byte/range dispatch, dead-payload elimination, and $O(1)$-stack tail loops (`manyFoldL`, `sepByFoldL`, `chainl1`).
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

### 2. Splice & Run the Compiled Parser (Stage 2 Module)

```haskell
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnboxedSums #-}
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
      [unboxed ParseRes#, shared skip DFA, single-pass scanUInt]
```

## Benchmarks

Measured with Criterion (`-O2`, GHC 9.12.4, Linux x86_64) across the 7 `flap` §6 benchmark grammars against `hasp-unfused` (staged lexer + staged DGNF ablation baseline), `flatparse`, `attoparsec`, `megaparsec`, `parsec`, and `alex`+`happy`. All implementations are cross-checked for 100% identical outputs via `cabal bench --benchmark-options=--verify`.

### Throughput & Latency (lower time / higher MB/s is better)

| Benchmark | Input | `hasp-fused` | `hasp-unfused` | `flatparse` | `attoparsec` | `megaparsec` | `parsec` | `alex+happy` |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| **csv** | 624 KB | **411 μs** (1,519 MB/s) | 3,235 μs (7.9×) | 442 μs | 2,409 μs | 1,123 μs | 18,540 μs | — |
| **json** | 78 KB | **57.2 μs** (1,363 MB/s) | 94.0 μs (1.6×) | 63.7 μs | 319 μs | 152 μs | 2,064 μs | 1,778 μs |
| **ppm** | 269 KB | **430 μs** (625 MB/s) | 7,020 μs (16.3×) | 498 μs | 2,876 μs | 2,579 μs | 15,590 μs | — |
| **pgn** | 256 KB | **561 μs** (456 MB/s) | 2,322 μs (4.1×) | 1,015 μs | 2,542 μs | 13,027 μs | — | — |
| **sexp** | 262 KB | **1.30 ms** (202 MB/s) | 2.33 ms (1.8×) | 1.60 ms | 2.83 ms | 2.34 ms | 11.08 ms | 10.63 ms |
| **dyck** | 30 KB | 154 μs (196 MB/s) | 1,206 μs (7.8×) | **146 μs** | 610 μs | 305 μs | 1,876 μs | — |
| **arith** | 262 KB | **1.53 ms** (171 MB/s) | 9.37 ms (6.1×) | 2.22 ms | 8.51 ms | 7.49 ms | — | — |

### Linear $O(n)$ Scaling (`hasp-fused`)

| Grammar | 1× | 2× | 4× | 8× |
|---|---:|---:|---:|---:|
| **sexp** (256 KB → 2 MB) | 1.30 ms | 2.63 ms (2.03×) | 5.30 ms (4.08×) | 10.76 ms (8.28×) |
| **pgn** (125 KB → 1 MB) | 278 μs | 557 μs (2.01×) | 1.13 ms (4.06×) | 2.26 ms (8.13×) |
| **json** (20 → 160 msgs) | 13.9 μs | 28.9 μs (2.08×) | 57.2 μs (4.12×) | 116.9 μs (8.42×) |

### Compile-Time IR & Fused DFA State Counts

| Grammar | DGNF NTs | Loops | Fused Prods | Generated DFA States |
|---|---:|---:|---:|---:|
| `dyck` | 4 | 0 | 7 | 4 |
| `sexp` | 3 | 1 | 13 | 8 |
| `ppm` | 5 | 1 | 14 | 9 |
| `csv` | 4 | 2 | 13 | 19 |
| `pgn` | 8 | 2 | 32 | 36 |
| `json` | 9 | 3 | 60 | 145 |
| `arith` | 16 | 3 | 76 | 191 |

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

# Cross-check all 7 benchmark grammars against all baseline libraries
cabal bench --benchmark-options=--verify

# Print compile-time IR and DFA state counts
cabal bench --benchmark-options=--stats

# Run Criterion benchmarks
cabal bench

# Full reproducible Nix build & test check
nix flake check
```
