# Documenting changes

Changes that affect users of aeson should be mentioned in `changelog.md`. It should contain
* A description
* The level of change, see [PVP](https://wiki.haskell.org/Package_versioning_policy)
* Where applicable
  * How to migrate existing code
  * When it should be used
  * What it supersedes

Add this entry under an `## Upcoming` header above existing releases.

The exact format of entries is not important as we'll go through everything before a release is made.

# Style guide

* 4 space indentation

## Pragmas

* One pragma on each line
* No alignment
* Sort lexicographically

```haskell
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
```

## Module declaration and exports

* Opening paren on its own line
* Prefix with commas
* End with `) where`

```haskell
module Data.Aeson.Types.ToJSON
    (
    -- * Core JSON classes
      ToJSON(..)
    -- * Liftings to unary and binary type constructors
    , ToJSON1(..)
    , toJSON1
    ) where
```

## Imports

* No alignment of import lists or qualifications
* Sort lexicographically (qualified imports will be last)
* No space between types and constructor lists
* Sort identifiers in import lists lexicographically

```haskell
import BarBar as B ((<>), foo)
import Foo as F
import Qux (Q(..), q)
import qualified A
```

## Development Workflow

To run aeson tests:

```
cabal test
```

Available test suites are `unit`, `prop`, `gold`. For most small fixes you
can run just `unit` while iterating, and then run the rest once you're done.

```
cabal test unit  # Quick tests and regression tests
cabal test prop  # More expensive tests
cabal test gold  # Many golden tests
```

To run all tests, including subpackages attoparsec-aeson and text-iso8601
(this is generally not necessary):

```
cabal test all
```

A ghci development experience would be:

1. `cabal repl unit`
2. `:r` to recompile
3. `Main.main` to run tests, or `:m Main; :main --pattern Foo` to run specific tests matched by pattern.

Of course before submitting a PR, the following steps are recommended:

1. `cabal test` - Run the entire suite of tests
2. Uncomment the `benchmarks` line in `cabal.project` - Run the benchmark tests if you believe your changes could affect the benchmarks.

### Running benchmarks

You need to install `cabal-plan` and `criterion-cmp`:

```
cabal install cabal-plan criterion-cmp
```

Then to build benchmarks we use a different project, which builds
`aeson` as a package with a different name to avoid rebuilding `criterion`
etc tools all the time. There is a helper script which usage
can be as simple as:

```
git checkout master
./bench.sh run -n master
git checkout your-branch
./bench.sh run -n your-branch
./bench.sh compare master your-branch
```

which will output a table like

```
Benchmark                             master   your-branch
Examples/decode/github-issues/lazy    1.77e-3  1.76e-3 -0.68%
Examples/decode/github-issues/strict  1.75e-3  1.69e-3 -3.29%
Examples/decode/jp100/lazy            1.97e-3  1.98e-3 +0.43%
Examples/decode/jp100/strict          1.94e-3  1.96e-3 +1.10%
Examples/decode/twitter100/lazy       1.54e-3  1.59e-3 +2.98%
Examples/decode/twitter100/strict     1.51e-3  1.51e-3 -0.20%
```

Run `./bench.sh help` for more details.
