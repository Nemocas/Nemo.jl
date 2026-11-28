# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and this project
tries to adhere to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

The following gives an overview of the changes compared to the previous releases. This list is not
complete, many more internal or minor changes were made, but we tried to only list those changes
which we think might affect some users directly.

## [0.58.0](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.58.0) - 2026-11-28

### Breaking changes

> [!CAUTION]
> These changes break compatibility from previous versions!

#### New or extended functionality

- [#2471](https://github.com/Nemocas/Nemo.jl/pull/2471) Allow converting p-adic numbers into q-adic fields

#### Miscellaneous changes

- [#2483](https://github.com/Nemocas/Nemo.jl/pull/2483) Add is_prime_power

### New or extended functionality

- [#2347](https://github.com/Nemocas/Nemo.jl/pull/2347) Support `rank` for Julia matrices over `ZZ` and `QQ`
- [#2474](https://github.com/Nemocas/Nemo.jl/pull/2474) Add `is_imaginary` for complex balls
- [#2480](https://github.com/Nemocas/Nemo.jl/pull/2480) Make `is_zero_entry` allocation-free for `ZZModMatrix`

### Performance improvements or improved testing

- [#2441](https://github.com/Nemocas/Nemo.jl/pull/2441) Speed up products of FLINT matrices with vectors

### Fixed bugs that returned incorrect results

- [#2373](https://github.com/Nemocas/Nemo.jl/pull/2373) Fix `FqField` coercion of polynomials over other fields
- [#2485](https://github.com/Nemocas/Nemo.jl/pull/2485) `is_square` and `is_square_with_sqrt` of inexact zero `QQ` and `ZZ` relative power series now agree with `sqrt`
- [#2485](https://github.com/Nemocas/Nemo.jl/pull/2485) `sqrt` of a `ZZ` relative power series of odd valuation now throws instead of returning a wrong root
- [#2485](https://github.com/Nemocas/Nemo.jl/pull/2485) Square roots of FLINT relative power series now have the right precision: `ceil(n/2)` for `O(x^n)`, and no terms beyond it over fields
- [#2492](https://github.com/Nemocas/Nemo.jl/pull/2492) Return the embedding from `embed(::fpField, ::fqPolyRepField)`

### Fixed bugs that resulted in unexpected errors

- [#2466](https://github.com/Nemocas/Nemo.jl/pull/2466) Fix `add!`, `sub!`, and `mul!` for `ArbMatrix`
- [#2482](https://github.com/Nemocas/Nemo.jl/pull/2482) Fix `^` with `typemin(Int)` exponents

### Other fixed bugs

- [#2455](https://github.com/Nemocas/Nemo.jl/pull/2455) Fix eigenvalue multiplicities for complex ball output
- [#2470](https://github.com/Nemocas/Nemo.jl/pull/2470) Treat balls containing zero as non-units

## [0.57.2](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.57.2) - 2026-11-02

### New or extended functionality

- [#2418](https://github.com/Nemocas/Nemo.jl/pull/2418) Add `sqrtmod_all`: every square root modulo a word-size integer
- [#2419](https://github.com/Nemocas/Nemo.jl/pull/2419) Add `from_roots` for polynomials over `ZZ`, `Z/nZ` and `GF(p)`
- [#2437](https://github.com/Nemocas/Nemo.jl/pull/2437) Add `roots_with_multiplicities`
- [#2454](https://github.com/Nemocas/Nemo.jl/pull/2454) Support `ZZRingElem` powers of matrices

### Performance improvements or improved testing

- [#2431](https://github.com/Nemocas/Nemo.jl/pull/2431) Speed up `fpField` and `zzModRing` arithmetic with a complete `nmod_t`

## [0.57.1](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.57.1) - 2026-10-16

### New or extended functionality

- [#2392](https://github.com/Nemocas/Nemo.jl/pull/2392) Add abstract type `FlintMatElem` for all FLINT matrix types; support `getindex!` and `Ref`/`Ptr` arguments to `nrows`, `ncols`, `is_square` for all of them
- [#2398](https://github.com/Nemocas/Nemo.jl/pull/2398) Define views for every FLINT matrix type, including RealMatrix, ArbMatrix, ComplexMatrix, AcbMatrix and ZZPolyRingMatrix
- [#2402](https://github.com/Nemocas/Nemo.jl/pull/2402) Add `log(b::Int, x)` for `RealFieldElem` and `ArbFieldElem`
- [#2402](https://github.com/Nemocas/Nemo.jl/pull/2402) Deprecate `log(x::RealFieldElem, prec::Int)` in favour of `log(x; precision = prec)`

### Performance improvements or improved testing

- [#2389](https://github.com/Nemocas/Nemo.jl/pull/2389) Add FLINT-backed `divexact` for Fq polynomials

### Fixed bugs that returned incorrect results

- [#2391](https://github.com/Nemocas/Nemo.jl/pull/2391) Fix `multiply_column!`, `multiply_row!` and `add_column!` of `ZZMatrix`, `ZZModMatrix` and `FpMatrix` returning wrong entries
- [#2407](https://github.com/Nemocas/Nemo.jl/pull/2407) Fix conversion of `Rational`s to `RealFieldElem`/`ArbFieldElem` returning a ball that does not contain the rational

### Fixed bugs that resulted in unexpected errors

- [#2384](https://github.com/Nemocas/Nemo.jl/pull/2384) Fix several methods that threw errors for valid arguments
- [#2386](https://github.com/Nemocas/Nemo.jl/pull/2386) Fix `round!(::ZZMatrix, ::RealMatrix)` and assigning float tuples to complex matrix entries

## [0.57.0](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.57.0) - 2026-10-07

### Breaking changes

> !These changes break compatibility from previous versions!

#### New or extended functionality

- [#2367](https://github.com/Nemocas/Nemo.jl/pull/2367) Add conversions from `QQFieldElem` to `ZZRingElem` and `Integer` types

#### Miscellaneous changes

- [#2234](https://github.com/Nemocas/Nemo.jl/pull/2234) Add `fqPolyRepField` coercions from nmod polynomials (imported from Hecke), add or fix a bunch of `set!` methods
- [#2364](https://github.com/Nemocas/Nemo.jl/pull/2364) Require `AbstractVector` scales in `rand` for `LocalizedEuclideanRing`, and `AbstractUnitRange{Int}` ranges in `rand` for Laurent and Puiseux series rings
- [#2369](https://github.com/Nemocas/Nemo.jl/pull/2369) Revert to FFLU for solve contexts over QQ
- [#2376](https://github.com/Nemocas/Nemo.jl/pull/2376) Change `rand(K::AbsSimpleNumField, r)` to return integer coefficients in `r` (not fractions); add `rand(K, r, d)` with a denominator range `d`
- [#2378](https://github.com/Nemocas/Nemo.jl/pull/2378) Update AbstractAlgebra to v0.51

## [0.56.2](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.56.2) - 2026-09-30

### New or extended functionality

- [#2321](https://github.com/Nemocas/Nemo.jl/pull/2321) Unify `non-square matrix` error messages
- [#2329](https://github.com/Nemocas/Nemo.jl/pull/2329) New function `digits_to_integer!` (inverse to `digits`)

### Fixed bugs that returned incorrect results

- [#2340](https://github.com/Nemocas/Nemo.jl/pull/2340) Fix three-arg `+`, `-`, `*`, `//` for real and complex fields

## [0.56.1](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.56.1) - 2026-06-31

### New or extended functionality

- [#2334](https://github.com/Nemocas/Nemo.jl/pull/2334) Update FLINT to v3.6.0

### Performance improvements or improved testing

- [#2315](https://github.com/Nemocas/Nemo.jl/pull/2315) Add in-place `mul!` specializations for modular matrices
- [#2316](https://github.com/Nemocas/Nemo.jl/pull/2316) Add `sub!` for `ZZModMatrix` / `FpMatrix`

### Fixed bugs that returned incorrect results

- [#2325](https://github.com/Nemocas/Nemo.jl/pull/2325) Fix a subtle bug in `digits!` for negative inputs

## [0.56.0](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.56.0) - 2026-06-09

### New or extended functionality

- [#2152](https://github.com/Nemocas/Nemo.jl/pull/2152) Add new function `is_probably_zero_det` (for `ZZMatrix`, `QQMatrix`)
- [#2212](https://github.com/Nemocas/Nemo.jl/pull/2212) New determinant function `det_hcol_hnf` for ZZMatrix
- [#2287](https://github.com/Nemocas/Nemo.jl/pull/2287) Added QadicField constructors from a defining polynomial (new in flint 3.5.0)
- [#2293](https://github.com/Nemocas/Nemo.jl/pull/2293) Wrap elementary_divisors from flint
- [#2294](https://github.com/Nemocas/Nemo.jl/pull/2294) Wrap det_lu and det_precomp for arb_mat
- [#2296](https://github.com/Nemocas/Nemo.jl/pull/2296) Improve conversion from ZZMatrix to QQMatrix
- [#2297](https://github.com/Nemocas/Nemo.jl/pull/2297) Improve snf_with_transform for ZZMatrix
- [#2299](https://github.com/Nemocas/Nemo.jl/pull/2299) Add discrete `convolution` of two vectors

### Performance improvements or improved testing

- [#2289](https://github.com/Nemocas/Nemo.jl/pull/2289) Added precomputed Artin-Schreier LUP for characteristic 2 qadic sqrt (new in flint 3.5.0)

### Fixed bugs that returned incorrect results

- [#2302](https://github.com/Nemocas/Nemo.jl/pull/2302) Throw error when calling ill-defined FqFieldElem coercion
- [#2304](https://github.com/Nemocas/Nemo.jl/pull/2304) Throw an error when calling `residue_field(ZZ, n)` if  `n` is not a prime number
- [#2309](https://github.com/Nemocas/Nemo.jl/pull/2309) Fix correctness bug in `*(::fpMatrix, ::UInt)` for large UInts

## [0.55.1](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.55.1) - 2026-05-16

### New or extended functionality
- [#2287](https://github.com/Nemocas/Nemo.jl/pull/2287) Added QadicField constructors from a defining polynomial (new in FLINT 3.5.0)
- [#2293](https://github.com/Nemocas/Nemo.jl/pull/2293) Wrap `elementary_divisors` from FLINT
- [#2294](https://github.com/Nemocas/Nemo.jl/pull/2294) Wrap `det_lu` and `det_precomp` for `arb_mat`


### Performance improvements or improved testing
- [#2289](https://github.com/Nemocas/Nemo.jl/pull/2289) Added precomputed Artin-Schreier LUP for characteristic 2 qadic sqrt (new in FLINT 3.5.0)

## [0.55.0](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.55.0) - 2026-04-30

### Breaking changes

> !These changes break compatibility from previous versions!

- [#2283](https://github.com/Nemocas/Nemo.jl/pull/2283) Update AbstractAlgebra to v0.49
- [#2228](https://github.com/Nemocas/Nemo.jl/pull/2228) Remove `zeros(::ZZPolyRingElem)` that should have been a `roots` method

### New or extended functionality

- [#2259](https://github.com/Nemocas/Nemo.jl/pull/2259) Add `primes_set`
- [#2275](https://github.com/Nemocas/Nemo.jl/pull/2275) Add inplace operations for integer divisions with divisors of type `ZZRingElem`
- [#2282](https://github.com/Nemocas/Nemo.jl/pull/2282) Update FLINT to v3.5.0

## [0.54.2](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.54.2) - 2026-04-24

### New or extended functionality

- [#2268](https://github.com/Nemocas/Nemo.jl/pull/2268) Add `isqrt!` for inplace floor square roots
- [#2269](https://github.com/Nemocas/Nemo.jl/pull/2269) Add allocation-free signed remainder `mod_sym!`
- [#2272](https://github.com/Nemocas/Nemo.jl/pull/2272) Add inplace operations for / improved performance of `div, cdiv, tdiv, fdiv` with inputs of the form `(ZZRingElem, Int)`

### Performance improvements or improved testing

- [#2270](https://github.com/Nemocas/Nemo.jl/pull/2270) Improve performance of `is_divisible_by`

### Fixed bugs that returned incorrect results

- [#2249](https://github.com/Nemocas/Nemo.jl/pull/2249) Fix `gcd`/`lcm` of a singleton ZZ vector to be non-negative
- [#2252](https://github.com/Nemocas/Nemo.jl/pull/2252) Fix `is_maxreal_type` for number fields
- [#2277](https://github.com/Nemocas/Nemo.jl/pull/2277) Fix MPoly constructors to enforce exponents being nonnegative
- [#2278](https://github.com/Nemocas/Nemo.jl/pull/2278) Unify behavior of `isone` for truncated identity matrices

## [0.54.1](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.54.1) - 2026-01-28

### Fixed bugs

- [#2242](https://github.com/Nemocas/Nemo.jl/pull/2242) Ensure `det` for 0x0 matrices returns 1
- [#2243](https://github.com/Nemocas/Nemo.jl/pull/2243) Add proper `min` for `Arb`s and `RealFieldElem`s

# [0.54.0](https://github.com/Nemocas/Nemo.jl/releases/tag/v0.54.0) - 2026-01-14

### Breaking changes

> !These changes break compatibility from previous versions!

- [#2158](https://github.com/Nemocas/Nemo.jl/pull/2158) Forbid (most) automatic polynomial ring coercions, use `change_base_ring` instead
- [#2229](https://github.com/Nemocas/Nemo.jl/pull/2229) Change the `prec` positional argument to a keyword argument for `derivative` and `integral` methods for `ComplexPolyRingElem` and `RealPolyRingElem`
- [#2233](https://github.com/Nemocas/Nemo.jl/pull/2233) Remove `replace!(::typeof(-), m::ZZMatrix)`

### New or extended functionality

- [#2191](https://github.com/Nemocas/Nemo.jl/pull/2191) Add `OneTo` method for `ZZRingElem`, returns ranges of new type `ZZOneTo`
- [#2222](https://github.com/Nemocas/Nemo.jl/pull/2222) Update to AbstractAlgebra 0.48

