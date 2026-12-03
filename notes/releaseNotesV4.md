# UnitTypes 4.0.0 release notes

2026-12-02; covers all changes since 3.2.0 (commit 1ca5bb8).

## Upgrading from 3.x
1. A package that defines measures with `@makeBaseMeasure`, `@makeMeasure` or `@relateMeasures` should call `@registerMeasures` from its `__init__` and drop any `__precompile__(false)`.
2. Delete your own definitions of `abs`, `hypot`, `zero`, `oneunit`, `round`, `floor`, `ceil`, `trunc`, `isfinite`, `isinf`, `isnan` or `norm` for measures, and of `Meter4` or `NewtonPerMeter`; UnitTypes now provides them.
3. Relate every product a non-SI measure (currency, counts) appears in with `@relateMeasures`; unrelated arithmetic on it now throws.
4. Review `≈` comparisons that relied on the old relative tolerance, uses of rpm as a frequency, and code expecting `Catchall` from `Newton*Second` or `KiloGramMeter2*RadianPerSecond`.

## Breaking changes

### New Base methods on AbstractMeasure can collide with downstream definitions
UnitTypes now defines these methods for all measures:
- `abs`, `isfinite`, `isinf`, `isnan`
- `hypot(x, ys...)`
- `zero(::Type{T})`, `oneunit(::Type{T})`, `oneunit(x)`
- `round(x, r; digits, sigdigits, base)`, `floor`, `ceil`, `trunc`
- `LinearAlgebra.norm` for measures and vectors of measures, through package extensions for LinearAlgebra and for StaticArrays

A package that defined any of these itself for `AbstractMeasure`, or for a subtype UnitTypes already covers, will fail to precompile with "Method overwriting is not permitted during Module precompilation".
Delete the package's own definition.
Mechanics.jl hit this with `Base.abs(x::T) where T<:AbstractMeasure` and removed it in its commit b8a0e48.

### Catchall arithmetic refuses non-SI dimensions
Catchall tracks only SI base dimensions plus angle.
A measure whose abstract dimension has no SI mapping, such as a currency, used to have that dimension skipped with a warning, so `Dollar(6) * Meter(2)` returned `12.0m` and `Dollar(6) / Second(2)` returned `3.0Hz`.
The generic `*`, `/`, `^`, `inv`, `getBaseDims` and `convert(T, ::Catchall)` now throw an ArgumentError for such a measure.
SI arithmetic no longer resolves to a type with non-SI dimensions, so a loaded `DollarPerFoot` cannot capture `Meter(2)^-1`.
Combine non-SI measures through `@relateMeasures`, whose methods cover every unit of each dimension; same-dimension addition, comparison and conversion are unchanged.
The new `isSITracked(x)` reports whether a measure can enter Catchall arithmetic.

### isapprox follows Base's default tolerance
The default was `rtol = atol`, so `≈` with no keywords meant exact equality and `atol=x` alone also applied a relative tolerance of x.
It is now Base's `rtol = atol > 0 ? 0 : √eps(Float64)`.
So `MilliMeter(3) ≈ MilliMeter(3.0000000001)` is true, and `atol=x` alone is purely absolute, in the units of the first argument.
A comparison that relied on the old relative slack needs an explicit `rtol`.

### RevolutionsPerMinute and RevolutionsPerSecond are angular velocities
They were Frequency, on a Hertz basis.
They are now AngularVelocity, with 1 rpm = 2π/60 rad/s, and convert to `RadianPerSecond` and `DegreePerSecond`, not to `Hertz`.

### Products that were Catchall now resolve to named types
- `Newton*Second` is `NewtonSecond`.
- `KiloGramMeter2*RadianPerSecond` is `NewtonMeterSecond`.
- `NewtonMeter*Second` is still Catchall, because angular momentum carries rad.
Code that dispatched on, or tested for, `Catchall` from these products must change.

### Meter4 and NewtonPerMeter are defined in UnitTypes
A package that still defines either creates its own distinct type of the same name, so code that loads both packages sees an ambiguous `Meter4` or `NewtonPerMeter` and arithmetic may resolve to the wrong one.
Delete the package's own definitions; Mechanics.jl has removed its definitions.

## Additions
- Rigid-body dynamics measures:
  - `NewtonSecond` (Momentum)
  - `NewtonMeterSecond` (AngularMomentum)
  - `KiloGramMeter2` (MassMomentOfInertia)
  - `Meter4` (AreaMomentOfInertia)
  - `RadianPerSecond` and `DegreePerSecond` (AngularVelocity)
  - `RadianPerSecond2` (AngularAcceleration)
  - `NewtonPerMeter` (LinearStiffness)
  - `NewtonSecondPerMeter` (LinearDamping)
  - `NewtonMeterPerRadian` (RotationalStiffness)
  - `NewtonMeterSecondPerRadian` (RotationalDamping)
- `@registerMeasures`: a package that defines measures calls it from its `__init__` so its registrations survive precompilation; `__precompile__(false)` is no longer needed.
- `isapprox` accepts a measure `atol`, such as `atol=MicroMeter(1)`, converted to the first argument's units.
- `hypot` and `norm` return the first argument's unit and throw an ArgumentError for mixed dimensions.
- LinearAlgebra and StaticArrays are weak dependencies, loaded only through extensions.

## Fixes
- `@relateMeasures` honors relations not expressed in base units: `Dollar/Foot = DollarPerFoot`, where `DollarPerFoot` is a base type but `Foot` is not, was evaluated as dollars per meter.
- `displayInUnits` always threw an UndefVarError; it now works, accepts an optional leading `io::IO`, checks dimensions by registered abstract type, and is exported.
- Catchall arithmetic no longer drops a non-SI dimension (see Breaking changes), which also fixes an order-dependent test failure where a test-defined `$/ft` type captured `Meter(2)^-1`.

## Infrastructure
- CI tests Julia `lts` (1.10, the compat floor) and `1` (latest stable, 1.13 at release) on Linux and Windows, replacing the pinned 1.10 to 1.12.
- julia-actions/cache v3; CompatHelper installs the latest Julia.
