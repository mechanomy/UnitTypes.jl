export AbstractMeasure, @makeBaseMeasure, @makeMeasure, @relateMeasures, toBaseFloat, abbreviation, @u_str, displayUnitTypes, displayInUnits
abstract type AbstractMeasure end

struct UnitTypeAttributes
  abstract::DataType # the abstract type of this type, say AbstractLength for MilliMeter
  base::DataType # Meter
  toBase::Function # function to numerically convert to the base unit; this would be overkill except for handling affine units
  fromBase::Function # function to numerically convert from the base unit
  abbreviation::String # "mm"
  isAffine::Bool
  dimensions::Dict{DataType,Int} # maps abstract dimension types to exponents, e.g. {AbstractLength=>1, AbstractTime=>-1}
end
const allUnitTypes = Dict{DataType, UnitTypeAttributes}() # const means allUnitTypes won't change from a Dict https://discourse.julialang.org/t/mutating-global-variable-during-precompilation/51478/2?u=bcon

# Registry mapping (AbstractType, exponent) → base result type, populated by addRelations.
# Used by registerPower (and makeJointConversions) to emit zero-alloc literal_pow methods.
const powerTypes = Dict{Tuple{DataType,Int}, DataType}()

"""
  `abbreviation(m::AbstractMeasure)::String`

  Returns the unit string for `m`.
"""
function abbreviation(m::AbstractMeasure)::String
  return UnitTypes.allUnitTypes[typeof(m)].abbreviation
end
@testitem "abbreviation()" begin
  @makeBaseMeasure LengthT MeterT "mT"
  @test UnitTypes.abbreviation(MeterT(3.4)) == "mT"
end

function displayUnitTypes()
  println("allUnitTypes=")
  display(sort(collect(allUnitTypes), by=x->string(x[1]))) # alphabetize and display
end

"""
  `macro makeBaseMeasure(quantityName, unitName, abbreviation::String, isAffine=false)`

  Make a new base measure which has no relationship to an existing unit.
  For example, in `@makeBaseMeasure Length Meter "m"`:
  * `quantityName` is the name of the measure, 'Length' above.
  * `unitName` is the name of the unit which will be used to make measures bearing that unit, 'Meter' above.
  * `abbreviation` is the abbreviation of the unit name, used in all string presentations of the measure.
  The macro will introduce `AbstractLength <: AbstractMeasure` and `Meter()` into the current scope.
  
  To get the measure's value in the base unit as a float, see toBaseFloat().
"""
macro makeBaseMeasure(quantityName, unitName, abbreviation::String)
  # println("makeBaseMeasure: Module:$(__module__) quantityName:$quantityName unitName:$unitName abbreviation:$abbreviation")
  abstractName = Symbol("Abstract"*String(quantityName)) #AbstractLength

  if unitName in keys(UnitTypes.allUnitTypes)
    @warn "$unitName is already defined, skipping"
    return
  end

  qts = [quote
      abstract type $abstractName <: UnitTypes.AbstractMeasure end
      export $abstractName #AbstractLength

      """
        This UnitType represents a basic measure of $($unitName) with units $($abbreviation).
      """
      struct $unitName <: $abstractName
        value::Float64 # the value on creation as measured in the unit
      end
      $unitName(x::T where T<:$abstractName) = $unitName( UnitTypes.allUnitTypes[typeof(x)].toBase(x.value) ) # conversion constructor: MilliMeter(Inch(1.0)) = 25.4mm
      export $unitName

      UnitTypes.setUnitType!(@__MODULE__, $unitName, UnitTypes.UnitTypeAttributes($abstractName, $unitName, x->x, x->x, $abbreviation, false, Dict{DataType,Int}($abstractName => 1))) # A base unit cannot be converted into another base unit, so its to/fromBase functions are =

      UnitTypes.makeSelfConversion($unitName, @__MODULE__)
      # UnitTypes.makeJointConversions($unitName) # define operations only on itself, as there cannot be any child measures yet
    end
  ]
  return esc( Expr(:block, qts...))
end
@testitem "@makeBaseMeasure" begin
  @makeBaseMeasure MeterTest MeterT "metT" 
  # @makeMeasure MeterT(1) = MilliMeterT(1000) "miliT" # u_str needs symbol uniqueness! when this was "mmT", it seemed to conflict with the @makeMeasure test definition of "mmT" and this conflict showed up as LoadError: UndefVarError: `MiliT` not defined in `Main.var"##233"`

  @testset "did the macro create the definitions we expect" begin
    @test isdefined(@__MODULE__, :AbstractMeterTest)
    @test isdefined(@__MODULE__, :MeterT)

    @makeBaseMeasure DensityTest DensityT "dennyT"
    @test_throws ArgumentError MeterT(1.2)*DensityT(3.4) # neither test dimension maps to SI, so with no @relateMeasures the product is undefined rather than a dimensionless Catchall
  end
  
  @testset "constructor" begin
    @test MeterT(3.4).value == 3.4
    # @show MeterT(2im).value # should imaginary error?
    @test MeterT(MeterT(3.4)).value == 3.4
  end

  @testset "allUnitTypes is populated" begin
    @test haskey(UnitTypes.allUnitTypes, MeterT)
    @test UnitTypes.allUnitTypes[MeterT].abstract == AbstractMeterTest
    @test UnitTypes.allUnitTypes[MeterT].base == MeterT
    @test UnitTypes.allUnitTypes[MeterT].toBase(10) ≈ 10
    @test UnitTypes.allUnitTypes[MeterT].fromBase(10) ≈ 10
    @test UnitTypes.allUnitTypes[MeterT].abbreviation == "metT"
  end
end

"""
  `macro makeMeasure(xFactor, relation, newType, newAbbreviation)`

  Creates a new Measure from an existing base measure using leading conversion factors.
  The ExistingUnitType must already exist; NewUnitType will be created.
  The equation `xFactor * ExistingUnitType = yFactor * NewUnitType` defines the conversion.
  ```
  @makeMeasure 1e-3 Meter = 1 MilliMeter "mm"
  ```

  Affine units (like Temperature) provide parenthesized anonymous functions as factors.
  xFactor converts NewUnitType values to ExistingUnitType; yFactor is the inverse.
  ```
  @makeMeasure (f->(f+459.67)*5/9) Kelvin = (k->k*9/5-459.67) Fahrenheit "°F"
  ```
"""
macro makeMeasure(xFactor, relation, newType, newAbbreviation)
  # xFactor      : scalar or (parenthesized) lambda — leading conversion factor for ExistingType
  # relation     : Expr(:(=), existingType, yFactor) — parsed from "ExistingType = yFactor"
  # newType      : Symbol for the new unit type
  # newAbbreviation : String abbreviation
  existingType = relation.args[1]
  yFactor      = relation.args[2]

  isFnFactor = xFactor isa Expr && xFactor.head == :(->)
  toBase   = isFnFactor ? xFactor : :(x -> x * $xFactor / $yFactor)
  fromBase = isFnFactor ? yFactor : :(x -> x * $yFactor / $xFactor)
  isAffine = contains(string(toBase), "+") || contains(string(fromBase), "+")

  qts = [quote
    existingSupertype = supertype($existingType)

    """
      This UnitType represents a basic measure of $($newType) with units $($newAbbreviation).
    """
    struct $newType <: existingSupertype
      value::Float64 # the value on creation as measured in the unit
    end
    $newType(x::T where T<:existingSupertype) = $newType( $fromBase(UnitTypes.allUnitTypes[typeof(x)].toBase(x.value) )) # conversion constructor
    export $newType

    UnitTypes.setUnitType!(@__MODULE__, $newType, UnitTypes.UnitTypeAttributes(existingSupertype, $existingType, $toBase, $fromBase, $newAbbreviation, $isAffine, UnitTypes.allUnitTypes[$existingType].dimensions))

    UnitTypes.makeSelfConversion($newType, @__MODULE__)
    UnitTypes.makeJointConversions($newType, @__MODULE__)
  end]
  return esc( Expr(:block, qts...))
end
@testitem "makeMeasure" begin
  @makeBaseMeasure LengthTest MeterT "mT"
  @makeBaseMeasure TemperatureTest KelvinT "KT"

  @makeMeasure (f->(f+459.67)*5/9) KelvinT = (k->k*9/5-459.67) FahrenheitT "FT"
  @makeMeasure (x->x/100) MeterT = (x->x*100) CentiMeterT "cmT"
  @makeMeasure 25.4/1000 MeterT = 1 InchT "inT"
  @makeMeasure 1/1000 MeterT = 1 KiloMeterT "KmT"

  @makeMeasure 12 InchT = 1 FootT "ft"

  @testset "subtyped" begin
    @test KelvinT <: AbstractMeasure
    @test KelvinT <: AbstractTemperatureTest
    @test FahrenheitT <: AbstractTemperatureTest
  end

  @testset "to/fromBase" begin # check that the functions work
    @test UnitTypes.allUnitTypes[FahrenheitT].toBase(32) ≈ 273.15
    @test UnitTypes.allUnitTypes[FahrenheitT].fromBase(273.15) ≈ 32
    @test UnitTypes.allUnitTypes[CentiMeterT].toBase(123) ≈ 1.23
    @test UnitTypes.allUnitTypes[CentiMeterT].fromBase(1.23) ≈ 123
    @test UnitTypes.allUnitTypes[InchT].toBase(1) ≈ 0.0254 
    @test UnitTypes.allUnitTypes[InchT].fromBase(1) ≈ 39.3700787
  end

  @testset "conversion constructor" begin
    @test isapprox(InchT(CentiMeterT(10)), InchT(3.937007), atol=1e-5)
  end

  # @testset "erroneous/re-definition" begin
    # re macroexpand() see https://github.com/JuliaLang/julia/issues/56733
    # @test_warn "MilliMeterT is already defined, cannot re-define" macroexpand(@__MODULE__, :( @makeMeasure2 MeterT = CentiMeterT "cmT" x->x/100 x->x*100  ))

    # @test_warn "mmT is already used by MilliMeterT, suggest choosing a unique unit" macroexpand(@__MODULE__, :( @makeMeasure MeterT(1) = MMeterT(5000) "mmT"  ))
    # @test_warn "mmT is already used by Main.var\"###236\".MilliMeterT, suggest choosing a unique unit" macroexpand(@__MODULE__, :( @makeMeasure MeterT(1) = MMeterT(5000) "mmT"  )) # 236 can change, there should be a better reference.. disabling check now
    # @test true # @makeMeasure MeterT(1) = MMeterT(5000) "mmT"  

    # @test_throws ArgumentError macroexpand(@__MODULE__, :( @makeMeasure MeterTNot(1) = MilliMeterT3(5000) "mmT3"  )) # error on LHS not existing
    # @test_throws ArgumentError macroexpand(@__MODULE__, :( @makeMeasure MeterT(1)*Seconds(3) = MilliMeterTS(5000) "mmTS"  )) # error on compound relations
  # end
end

"""
  `struct UnitStepRange{T<:AbstractMeasure}`

  A lazy, allocation-free stepped range over a consistent unit type.
  Constructed by the `start:step:stop` colon syntax when all three share the same abstract dimension.
  The element type is determined by `start`; `step` and `stop` are converted to match.
"""
struct UnitStepRange{T<:AbstractMeasure} <: AbstractVector{T}
  start::T
  step::T
  stop::T
end
Base.size(r::UnitStepRange) = (max(0, floor(Int, (r.stop.value - r.start.value) / r.step.value) + 1),)
Base.getindex(r::UnitStepRange{T}, i::Int) where T = T(r.start.value + (i - 1) * r.step.value)
export UnitStepRange

Base.Broadcast.broadcastable(x::AbstractMeasure) = Ref(x)
Base.:*(r::AbstractRange{<:Number}, m::T) where T<:AbstractMeasure = T.(r .* m.value)
Base.:*(m::T, r::AbstractRange{<:Number}) where T<:AbstractMeasure = T.(m.value .* r)

"""
  `zero(T)`, `oneunit(T)` for a measure type or instance.

  `zero(MilliMeter)` is `MilliMeter(0)` and `oneunit(MilliMeter(2))` is `MilliMeter(1)`, as generic code like `zeros(T, n)`, `sum` of an empty collection and StaticArrays expects.
"""
Base.zero(::Type{T}) where {T<:AbstractMeasure} = T(0)
Base.oneunit(::Type{T}) where {T<:AbstractMeasure} = T(1)
Base.oneunit(x::T) where {T<:AbstractMeasure} = T(1)
@testitem "zero and oneunit" begin
  @test zero(MilliMeter) === MilliMeter(0)
  @test zero(MilliMeter(3)) === MilliMeter(0)
  @test oneunit(MilliMeter) === MilliMeter(1)
  @test oneunit(MilliMeter(2)) === MilliMeter(1)
  @test zeros(MilliMeter, 3) == [MilliMeter(0), MilliMeter(0), MilliMeter(0)]
  @test sum(MilliMeter[]) === MilliMeter(0)
  @test fill(zero(Newton), 2) == [Newton(0), Newton(0)]
end

"""
  `round(x, r=RoundNearest; digits, sigdigits, base)`, and likewise `floor`, `ceil` and `trunc`.

  Rounds in the measure's own unit, so `round(MilliMeter(12.00000003); digits=3)` is `MilliMeter(12.0)`.
"""
Base.round(x::T, r::RoundingMode=RoundNearest; kwargs...) where {T<:AbstractMeasure} = T(round(x.value, r; kwargs...))
Base.floor(x::AbstractMeasure; kwargs...) = round(x, RoundDown; kwargs...)
Base.ceil(x::AbstractMeasure; kwargs...) = round(x, RoundUp; kwargs...)
Base.trunc(x::AbstractMeasure; kwargs...) = round(x, RoundToZero; kwargs...)
@testitem "round floor ceil trunc" begin
  @test round(MilliMeter(12.00000003); digits=3) === MilliMeter(12.0)
  @test round(MilliMeter(12.5)) === MilliMeter(12.0)
  @test round(MilliMeter(12.5), RoundUp) === MilliMeter(13.0)
  @test round(Meter(1234.5678); sigdigits=3) === Meter(1230.0)
  @test round.([MilliMeter(1.23456), MilliMeter(2.34567)]; digits=2) == [MilliMeter(1.23), MilliMeter(2.35)]
  @test floor(Inch(1.79); digits=1) === Inch(1.7)
  @test ceil(Inch(1.71); digits=1) === Inch(1.8)
  @test trunc(Degree(-1.7)) === Degree(-1.0)
  @test floor(Celsius(-0.5)) === Celsius(-1.0)
end

"""
  `withValue(x, v)`

  A measure of the same unit as `x` with value `v`; for Catchall the dimensions of `x` are kept and `v` is in SI base units.
"""
withValue(x::T, v::Real) where {T<:AbstractMeasure} = T(v)

"""
  `abs(x)`, `hypot(x, ys...)`

  `abs` keeps the measure's unit.
  `hypot` takes any number of measures of one dimension and returns the first argument's unit, converting the others to it: `hypot(MilliMeter(3), Meter(0.004)) == MilliMeter(5)`.
  Measures of different dimensions throw an ArgumentError.
  `LinearAlgebra.norm` of a vector of measures is defined, by the same rule, in ext/UnitTypesLinearAlgebraExt.jl.
"""
Base.abs(x::AbstractMeasure) = withValue(x, abs(x.value))
Base.isfinite(x::AbstractMeasure) = isfinite(x.value)
Base.isinf(x::AbstractMeasure) = isinf(x.value)
Base.isnan(x::AbstractMeasure) = isnan(x.value)
Base.hypot(x::AbstractMeasure, ys::AbstractMeasure...) = withValue(x, hypot(x.value, map(y -> sameUnitValue(x, y), ys)...))
@testitem "abs and hypot" begin
  @test abs(MilliMeter(-3)) === MilliMeter(3)
  @test isfinite(MilliMeter(3)) && !isfinite(MilliMeter(Inf))
  @test isinf(MilliMeter(-Inf)) && !isinf(MilliMeter(3))
  @test isnan(MilliMeter(NaN)) && !isnan(MilliMeter(3))
  @test hypot(MilliMeter(3), MilliMeter(4)) === MilliMeter(5)
  @test hypot(MilliMeter(3), Meter(0.004)) ≈ MilliMeter(5)
  @test hypot(MilliMeter(3), Meter(0.004)) isa MilliMeter
  @test hypot(Meter(0.003), MilliMeter(4)) ≈ Meter(0.005)
  @test hypot(MilliMeter(2), MilliMeter(3), MilliMeter(6)) ≈ MilliMeter(7)
  @test hypot(MilliMeter(1), MilliMeter(2), MilliMeter(4), MilliMeter(10)) ≈ MilliMeter(11)
  @test hypot(MilliMeter(-3)) === MilliMeter(3)
  @test_throws ArgumentError hypot(MilliMeter(3), Second(4))
  x = Newton(3) * Ampere(1)
  y = Newton(4) * Ampere(1)
  @test hypot(x, y) ≈ Newton(5) * Ampere(1)
  @test abs(Newton(-3) * Ampere(1)) ≈ x
end

"""
  `defaultRtol(atol)`, `toleranceIn(T, atol)`, `toleranceBase(atol)`

  Support the measure `isapprox` methods.
  The default rtol follows Base: zero when atol is positive, otherwise √eps(Float64).
  A measure atol is converted to the compared measure's units (toleranceIn) or to SI base units for Catchall (toleranceBase); a Real atol is taken as is.
"""
defaultRtol(atol::Real) = atol > 0 ? 0.0 : sqrt(eps(Float64))
defaultRtol(atol::AbstractMeasure) = defaultRtol(atol.value)
toleranceIn(::Type{T}, atol::Real) where {T} = atol
toleranceIn(::Type{T}, atol::AbstractMeasure) where {T<:AbstractMeasure} = convert(T, atol).value
toleranceBase(atol::Real) = atol
toleranceBase(atol::AbstractMeasure) = toBaseFloat(atol)
@testitem "isapprox defaults and measure atol" begin
  @test isapprox(MilliMeter(3), MilliMeter(3.0000000001))
  @test MilliMeter(3) ≈ MilliMeter(3.0000000001)
  @test !isapprox(MilliMeter(3), MilliMeter(3.001))
  @test MilliMeter(25.4) ≈ Inch(1.0000000001)
  @test isapprox(MilliMeter(3), MilliMeter(3.5); atol=1)
  @test !isapprox(MilliMeter(3), MilliMeter(3.5); atol=0.1)
  @test isapprox(Meter(1), Meter(1.0000004); atol=MilliMeter(1e-3))
  @test !isapprox(Meter(1), Meter(1.000002); atol=MilliMeter(1e-3))
  @test isapprox(MilliMeter(1000), Meter(1.0000004); atol=MicroMeter(1))
  @test isapprox(Newton(2)*Ampere(3), Newton(2)*Ampere(3.0000000001))
  @test isapprox(Newton(2)*Ampere(3), Newton(2)*Ampere(3.1); atol=Newton(1)*Ampere(1))
  @test_throws Exception isapprox(Meter(1), Meter(1); atol=Second(1)) # atol must share the compared dimension
end

"""
  makeSelfConversions(newType)

  Defines function overloads for common operations like `convert`, `isapprox`, `isequal`, `isless`, +-/* between instances of a new UnitType.
"""
function makeSelfConversion(newType, mod=@__MODULE__)
  # something about lowering requires passing the calling module from @makeBaseMeasure into here as just calling @__MODULE__ is undefined.
  uta = allUnitTypes[newType]
  abstractType = uta.abstract
  if uta.isAffine
    # if affine, we can only +- within the type, can't Kelvin+Celsius without messing around with zero points.
    mod.eval( quote 
      if !hasmethod(Base.:+, Tuple{$newType, $newType})
        Base.:+(x::$newType, y::$newType) = $newType(x.value + y.value) 
      end
      if !hasmethod(Base.:-, Tuple{$newType, $newType})
        Base.:-(x::$newType, y::$newType) = $newType(x.value - y.value) 
      end
    end)
  end

  mod.eval( quote 
    if !hasmethod(Base.isapprox, Tuple{$newType, $newType})
      Base.isapprox(x::$newType, y::$newType; atol::Union{Real,UnitTypes.AbstractMeasure}=0, rtol::Real=UnitTypes.defaultRtol(atol)) = isapprox( x.value, y.value, atol=UnitTypes.toleranceIn($newType, atol), rtol=rtol) 
    end

    if !hasmethod(Base.isless, Tuple{$newType, $newType} )
      Base.isless(x::$newType, y::$newType) = x.value < y.value 
    end

    if !hasmethod(Base.:+, Tuple{Number, $newType})
      Base.:+(x::Number, y::$newType) = $newType(x+y.value) 
    end
    if !hasmethod(Base.:+, Tuple{$newType, Number})
      Base.:+(x::$newType, y::Number) = $newType(x.value+y) 
    end
    if !hasmethod(Base.:-, Tuple{Number, $newType})
      Base.:-(x::Number, y::$newType) = $newType(x-y.value) 
    end
    if !hasmethod(Base.:-, Tuple{$newType, Number})
      Base.:-(x::$newType, y::Number) = $newType(x.value-y) 
    end

    if !hasmethod(Base.:+, Tuple{$newType, $newType})
      Base.:+(x::$newType, y::$newType) = $newType(x.value+y.value) 
    end
    if !hasmethod(Base.:-, Tuple{$newType, $newType})
      Base.:-(x::$newType, y::$newType) = $newType(x.value-y.value) 
    end
    if !hasmethod(Base.:-, Tuple{$newType})
      Base.:-(x::$newType) = x * -1 # leading negation
    end

    if !hasmethod(Base.:*, Tuple{$newType, Number})
      Base.:*(x::$newType, y::U) where U<:Number = $newType(x.value*y) 
      Base.:*(x::T, y::$newType) where T<:Number = $newType(x*y.value)
    end

    if !hasmethod(Base.:/, Tuple{$newType, Number})
      Base.:/(x::$newType, y::U) where U<:Number = $newType(x.value/y)
    end

    if !hasmethod(Base.rem, Tuple{$newType, $newType})
      Base.rem(x::$newType, y::$newType) = $newType(rem(x.value, y.value, RoundNearest)) # required for _colon
      # Base.rem(x::$newType, y::$newType, r::RoundingMode) = $newType(rem(x.value, y.value, r)) ..define others? https://github.com/JuliaLang/julia/blob/d665f8980f2bada7cd87fd79610ab769e44e95f7/base/div.jl#L114
    end

    if !hasmethod(Base.zero, Tuple{$newType})
      Base.zero(x::$newType) = $newType(0) #zero() seems to be required for _colon()
    end

    if !hasmethod(Base.:(:), Tuple{$newType, $abstractType, $abstractType})
      Base.:(:)(start::$newType, step::$abstractType, stop::$abstractType) = UnitTypes.UnitStepRange(start, $newType(step), $newType(stop))
    end
    if !hasmethod(Base.:(:), Tuple{$newType, $abstractType})
      Base.:(:)(start::$newType, stop::$abstractType) = UnitTypes.UnitStepRange(start, $newType(1), $newType(stop))
    end
    (::Type{$newType})(r::AbstractRange{<:Number}) = $newType.(r)
    (::Type{$newType})(x::UnitTypes.Catchall) = convert($newType, x) # Gram(rho*l*w*h), defined per type since a generic method is ambiguous with the struct's untyped constructor

  end)

end
@testitem "makeSelfConversion" begin
  @makeBaseMeasure LengthTest MeterT "mT" 
  @makeBaseMeasure SoundTest GrowlT "gT" 
  @makeBaseMeasure TemperatureTest KelvinT "KT"

  @testset "convert" begin
    @test isa( convert(MeterT, MeterT(1.2)), MeterT)
    @test Meter(Catchall(1.2, BaseDimensions(length=1))) ≈ Meter(1.2) # per-type T(x::Catchall) constructor
    @test_throws MethodError convert(GrowlT, MeterT(1.2)) #  MethodError: Cannot `convert` an object of type Main.var"##238".MeterT to an object of type Main.var"##238".GrowlT
  end

  @testset "isapprox" begin
    @test MeterT(1.2) ≈ MeterT(1.2)
  end

  @testset "isequal" begin
    @test MeterT(3.4) == MeterT(3.4)
    @test MeterT(3.4) != MeterT(1.2)
    @test MeterT(3.4) != GrowlT(3.4) 
  end

  @testset "less than" begin
    @test MeterT(1.2) < MeterT(3.4)
    @test MeterT(1.2) <= MeterT(3.4)
    @test MeterT(3.4) > MeterT(1.2)
    @test MeterT(3.4) >= MeterT(1.2)
    @test_throws MethodError MeterT(1.2) < GrowlT(3.4)
  end

  @testset "addition" begin
    @test MeterT(1) + MeterT(10) ≈ MeterT(11)
    @test KelvinT(1) + KelvinT(2) ≈ KelvinT(3)
    @test length(methods(Base.:+, (MeterT, MeterT))) == 1
  end

  @testset "subtraction" begin
    @test MeterT(2) - MeterT(0.1) ≈ MeterT(1.9)
  end

  @testset "multiply divide" begin
    @test MeterT(3)*3 ≈ MeterT(9)
    @test 3*MeterT(3) ≈ MeterT(9)
    @test MeterT(3)/3 ≈ MeterT(1)

    @test -MeterT(3) ≈ MeterT(-3)
    @test MeterT(5) + MeterT(-3) ≈ MeterT(2)
    @test MeterT(5) + -MeterT(3) ≈ MeterT(2)
  end

  @testset "broadcasting" begin
    @test isa([1,2,3] .* MeterT(4), Vector{MeterT})
    for m in MeterT.([1,2,3])
      @test m≈MeterT(1) || m≈MeterT(2) || m≈MeterT(3)
    end
  end
  @testset "range unit multiply" begin
    a = MeterT(1:.1:5)
    @test a[1] ≈ MeterT(1)

    b = MeterT(1:5)
    @test b[1] ≈ MeterT(1)

    c = (1:5)u"mT"
    @test c[1].value ≈ 1.0

    d = (1:.1:5)u"mT"
    @test d[1].value ≈ 1.0
  end
 
  @testset "range" begin
    c = LinRange(MeterT(10), MeterT(20), 4)
    @test c[1] ≈ MeterT(10)
    @test c[2] ≈ MeterT(13+1/3)
    @test last(c) ≈ MeterT(20)
  end

  @testset "range _colon" begin
    b = MeterT(1) : MeterT(0.3) : MeterT(2)
    @test b[1] ≈ MeterT(1)
    @test b[2] ≈ MeterT(1.3)
    @test last(b) ≈ MeterT(1.9)

    @test_throws MethodError GrowlT(1) : MeterT(0.3) : MeterT(2)
    @test_throws MethodError MeterT(1) : GrowlT(0.3) : MeterT(2)
    @test_throws MethodError MeterT(1) : MeterT(0.3) : GrowlT(2)

    b = MeterT(2) : MeterT(-0.3) : MeterT(1)
    @test b[1] ≈ MeterT(2)

    b = MeterT(1) : MeterT(1) : MeterT(5)
    @test b[1] ≈ MeterT(1)
    @test b[5] ≈ MeterT(5)

    c = MeterT(1) : MeterT(3)
    @test c[1] ≈ MeterT(1)
    @test c[2] ≈ MeterT(2)
    @test last(c) ≈ MeterT(3)
    c = MeterT(1) : MeterT(5)
    @test c[1] ≈ MeterT(1)
    @test last(c) ≈ MeterT(5)
  end
end

"""
  makeJointConversions(newType) 
  
  Defines function overloads for common operations like `convert`, `isapprox`, `isequal`, `isless`, +-/* between a new UnitType and all existing UnitTypes.
"""
function makeJointConversions(newType=nothing, mod=@__MODULE__) # optional argument to only run on the newly created type, for makeMeasure()
  for a in Dict(newType=>allUnitTypes[newType]) # match structure of allUnitTypes
    for b in allUnitTypes 
      if supertype(a.first) == supertype(b.first) # can only convert/isapprox/+- within the same measures
        mod.eval( quote
          if !hasmethod(Base.convert, (Type{$(a.first)}, $(b.first)) )
            Base.convert(::Type{$(a.first)}, y::$(b.first)) = $(a.first)( $(a.second.fromBase)( $(b.second.toBase)(y.value)) ) # convert b to its base, then a fromBase
          end
          if !hasmethod(Base.convert, (Type{$(b.first)}, $(a.first)) )
            Base.convert(::Type{$(b.first)}, y::$(a.first)) = $(b.first)( $(b.second.fromBase)( $(a.second.toBase)(y.value)) )
          end

          # specific outer constructors: more specific than the generic conversion constructor,
          # so Julia dispatches here first — captured functions mean zero runtime dict lookup.
          # Use (::Type{T})(y::S) = ... syntax because $(a.first) interpolates as a qualified
          # name (UnitTypes.Foo) which is not valid as a bare function definition target.
          if !any(m -> m.sig == Tuple{Type{$(a.first)}, $(b.first)}, methods($(a.first)))
            (::Type{$(a.first)})(y::$(b.first)) = $(a.first)( $(a.second.fromBase)( $(b.second.toBase)(y.value)) )
          end
          if !any(m -> m.sig == Tuple{Type{$(b.first)}, $(a.first)}, methods($(b.first)))
            (::Type{$(b.first)})(y::$(a.first)) = $(b.first)( $(b.second.fromBase)( $(a.second.toBase)(y.value)) )
          end

          if !hasmethod(Base.isapprox, ($(a.first), $(b.first)) )
            Base.isapprox(x::$(a.first), y::$(b.first); atol::Union{Real,UnitTypes.AbstractMeasure}=0, rtol::Real=UnitTypes.defaultRtol(atol)) = isapprox( x.value, convert($(a.first),y).value, atol=UnitTypes.toleranceIn($(a.first), atol), rtol=rtol) # a measure atol is converted to the units of x; a Real atol is taken in the units of x
          end
          if !hasmethod(Base.isapprox, ($(b.first), $(a.first)) )
            Base.isapprox(x::$(b.first), y::$(a.first); atol::Union{Real,UnitTypes.AbstractMeasure}=0, rtol::Real=UnitTypes.defaultRtol(atol)) = isapprox( x.value, convert($(b.first),y).value, atol=UnitTypes.toleranceIn($(b.first), atol), rtol=rtol) 
          end

          if !hasmethod(Base.isequal, ($(a.first), $(b.first)) )
            Base.isequal(x::$(a.first), y::$(b.first)) = x.value == convert(($a.first),y).value
          end
          if !hasmethod(Base.isequal, ($(b.first), $(a.first)) )
            Base.isequal(x::$(b.first), y::$(a.first)) = x.value == convert(($b.first),y).value
          end

          if !hasmethod(Base.isless, ($(a.first), $(b.first)) )
            Base.isless(x::$(a.first), y::$(b.first)) = x.value < convert($(a.first),y).value # other <> ops are defined from this
          end
          if !hasmethod(Base.isless, ($(b.first), $(a.first)) )
            Base.isless(x::$(b.first), y::$(a.first)) = x.value < convert($(b.first),y).value # other <> ops are defined from this
          end
        end)
        # Base.:+(<:Number) not implemented to prevent random numbers from assuming UnitTypes, the point is to be explicit

        mod.eval( quote
          if !($(a.second.isAffine) || $(b.second.isAffine))
            if !hasmethod(Base.:+, ($(a.first),$(b.first))) 
              Base.:+(x::$(a.first), y::$(b.first)) = $(a.first)( $(a.second.fromBase)( $(a.second.toBase)(x.value) + $(b.second.toBase)(y.value))) 
            end
            if !hasmethod(Base.:+, ($(b.first),$(a.first))) 
              Base.:+(x::$(b.first), y::$(a.first)) = $(b.first)( $(b.second.fromBase)( $(b.second.toBase)(x.value) + $(a.second.toBase)(y.value))) 
            end
            if !hasmethod(Base.:-, ($(a.first),$(b.first))) 
              Base.:-(x::$(a.first), y::$(b.first)) = $(a.first)( $(a.second.fromBase)( $(a.second.toBase)(x.value) - $(b.second.toBase)(y.value))) 
            end
            if !hasmethod(Base.:-, ($(b.first),$(a.first))) 
              Base.:-(x::$(b.first), y::$(a.first)) = $(b.first)( $(b.second.fromBase)( $(b.second.toBase)(x.value) - $(a.second.toBase)(y.value))) 
            end
          end

          # if affine, we can only +- within the type, can't Kelvin+Celsius without messing around with zero points
          if $(a.second.isAffine) && $(b.second.isAffine) && $(a.first)==$(b.first) 
            if !hasmethod(Base.:+, ($(a.first),$(b.first))) 
              Base.:+(x::$(a.first), y::$(b.first)) = $(a.first)(x.value + y.value)
            end
            if !hasmethod(Base.:+, ($(b.first),$(a.first))) 
              Base.:+(x::$(b.first), y::$(a.first)) = $(b.first)(x.value + y.value)
            end
            if !hasmethod(Base.:-, ($(a.first),$(b.first))) 
              Base.:+(x::$(a.first), y::$(b.first)) = $(a.first)(x.value - y.value)
            end
            if !hasmethod(Base.:-, ($(b.first),$(a.first))) 
              Base.:+(x::$(b.first), y::$(a.first)) = $(b.first)(x.value - y.value)
            end
          end
        end)
      end

      # # add */ if the resultant type already exists...
      # if hasmethod(Base.:/, (a.first, b.first)) # 
      # # if supertype(a.first) == supertype(b.first) # can only convert/isapprox/+- within the same measures
      #   baseA = getBaseType(a.first)
      #   baseB = getBaseType(b.first)
      #   println("adding math with a:$(a.first)::$baseA, $(b.first)::$baseB")
      #        if !hasmethod(Base.:*, ($(a.first), $(b.first))) 
      #         Base.:*(x::$(a.first), y::$(b.first)) = convert($baseA, x)*convert($baseB, y)  #just convert to base and * since it's too hard to find Foot^2 and handle if it doesn't exist yet
      #       end
      #       if !hasmethod(Base.:*, ($(b.first), $(a.first))) 
      #         Base.:*(x::$(b.first), y::$(a.first)) = convert($baseB, x)*convert($baseA, y)
      #       end
      #       # divide works if we have a/b::baseB
      #       if !hasmethod(Base.:/, ($(baseA),$(baseB)))
      #         Base.:/(x::$(a.first), y::$(b.first)) = convert($baseA, x)/convert($baseB,y)
      #       end     

    end
  end

  # define zero-alloc Base.literal_pow methods for any registered integer power relations
  abstractType = supertype(newType)
  toBase = allUnitTypes[newType].toBase
  for ((absT, n), baseResultType) in powerTypes
    absT == abstractType || continue
    fromBase = allUnitTypes[baseResultType].fromBase
    valN = Val{n}
    mod.eval(quote
      if !UnitTypes.hasExactMethod(Base.literal_pow, (typeof(^), $newType, $valN))
        Base.literal_pow(::typeof(^), x::$newType, ::$valN) = $baseResultType($fromBase($toBase(x.value)^$n))
      end
    end)
  end
end
@testitem "makeJointConversions" begin
  @makeBaseMeasure LengthTest MeterT "mtT" 
  @makeBaseMeasure SoundTest GrowlT "gT" 
  @makeBaseMeasure TemperatureTest KelvinT "KT"

  @makeMeasure (x->(x+459.67)*5/9) KelvinT = (k->k*9/5-459.67) FahrenheitT "FT"
  @makeMeasure 1e-2 MeterT = 1 CentiMeterT "cmT"
  @makeMeasure (x->x*0.0254) MeterT = (x->x/0.0254) InchT "inT"

  @testset "convert" begin
    @test isa( convert(MeterT, MeterT(1.2)), MeterT)
    @test isa( convert(MeterT, CentiMeterT(1.2)), MeterT)
    @test isa( convert(CentiMeterT, MeterT(1.2)), CentiMeterT)

    @test isapprox( convert(CentiMeterT, MeterT(1.234)), CentiMeterT(123.4), atol=1e-3)

    @test convert(InchT, CentiMeterT(3.048)).value ≈ 1.2 
    @test convert(CentiMeterT, InchT(1.2)).value ≈ 3.048 

    @test_throws MethodError convert(GrowlT, MeterT(1.2)) #  MethodError: Cannot `convert` an object of type Main.var"##238".MeterT to an object of type Main.var"##238".GrowlT
  end

  @testset "isapprox" begin
    @test InchT(1.2) ≈ InchT(1.2)
    @test InchT(1.2) ≈ CentiMeterT(3.048)
    @test MeterT(0.03048) ≈ CentiMeterT(3.048)
    @test CentiMeterT(3.048) ≈ MeterT(0.03048)
    @test isapprox( FahrenheitT(32), KelvinT(273.15), atol=1e-3)
    @test isapprox( KelvinT(273.15), FahrenheitT(32), atol=1e-3)
  end

  @testset "isequal" begin
    @test MeterT(3.4) == MeterT(3.4)
    @test MeterT(3.4) != MeterT(1.2)
    @test MeterT(3.4) != GrowlT(3.4) 

    @test MeterT(1.2) ≈ CentiMeterT(120)
    @test MeterT(1).value == convert(MeterT, CentiMeterT(100)).value 
  end

  @testset "less than" begin
    @test MeterT(1.2) < MeterT(3.4)
    @test MeterT(1.2) <= MeterT(3.4)
    @test MeterT(3.4) > MeterT(1.2)
    @test MeterT(3.4) >= MeterT(1.2)

    @test CentiMeterT(1.2) < MeterT(1.2)
    @test CentiMeterT(1200) > MeterT(1.2)

    @test_throws MethodError MeterT(1.2) < GrowlT(3.4)
  end

  @testset "addition" begin
    @test MeterT(1) + CentiMeterT(10) ≈ MeterT(1.1)
    @test CentiMeterT(100) + MeterT(1) ≈ MeterT(2)

    @test KelvinT(1) + KelvinT(2) ≈ KelvinT(3)
    @test isapprox(FahrenheitT(1) + FahrenheitT(2), FahrenheitT(3), atol=1e-3)

    @test length(methods(Base.:+, (FahrenheitT, FahrenheitT))) == 1
    @test length(methods(Base.:+, (FahrenheitT, KelvinT))) == 0
    @test length(methods(Base.:+, (KelvinT, FahrenheitT))) == 0
    @test_throws MethodError KelvinT(100) + FahrenheitT(32) # no method matching +, can't add cross-bases by default
  end

  @testset "subtraction" begin
    @test MeterT(2) - CentiMeterT(100) ≈ MeterT(1)
    @test CentiMeterT(200) - MeterT(1) ≈ MeterT(1)
    @test KelvinT(3) - KelvinT(1) ≈ KelvinT(2)
  end

  @testset "multiply divide" begin
    @test MeterT(3)*3 ≈ MeterT(9)
    @test 3*MeterT(3) ≈ MeterT(9)
    @test MeterT(3)/3 ≈ MeterT(1)

    @test -MeterT(3) ≈ MeterT(-3)
    @test MeterT(5) + MeterT(-3) ≈ MeterT(2)
    @test MeterT(5) + -MeterT(3) ≈ MeterT(2)
  end
  
  @makeBaseMeasure AreaT Meter2T "m^2"
  @relateMeasures MeterT*MeterT=Meter2T
  @testset "multiply between types" begin
    @test MeterT(3)*CentiMeterT(1) ≈ Meter2T(0.03)
    @test MeterT(1)*InchT(1) ≈ Meter2T(0.0254)
  end
  @testset "divide between types" begin
    @test Meter2T(4)/MeterT(2) ≈ MeterT(2)
    @test Meter2T(1)/CentiMeterT(1) ≈ MeterT(100)
    @test isapprox(Meter2T(1)/InchT(1), MeterT(1/0.0254), atol=1e-3)
  end

  @testset "broadcasting" begin
    @test isa([1,2,3] .* MeterT(4), Vector{MeterT})
    for m in MeterT.([1,2,3])
      @test m≈MeterT(1) || m≈MeterT(2) || m≈MeterT(3)
    end
  end

  @testset "range" begin
    c = LinRange(MeterT(10), MeterT(20), 4)
    @test c[1] ≈ MeterT(10)
    @test c[2] ≈ MeterT(13+1/3)
    @test last(c) ≈ MeterT(20)
  end

  @testset "range _colon" begin
    b = MeterT(1) : MeterT(0.3) : MeterT(2)
    @test b[1] ≈ MeterT(1)
    @test b[2] ≈ MeterT(1.3)
    @test last(b) ≈ MeterT(1.9)

    bc = MeterT(1) : CentiMeterT(30) : MeterT(2)
    @test bc[1] ≈ MeterT(1)
    @test bc[2] ≈ MeterT(1.3)
    @test last(bc) ≈ MeterT(1.9)

    @test_throws MethodError GrowlT(1) : MeterT(0.3) : MeterT(2)
    @test_throws MethodError MeterT(1) : GrowlT(0.3) : MeterT(2)
    @test_throws MethodError MeterT(1) : MeterT(0.3) : GrowlT(2)
  end
end

function skipSymbolBlock(eexp)
  if eexp.head == :block
    return eexp.args[2]
  else
    return eexp
  end
end

# hasmethod() returns true for parametric catch-alls (e.g. *(T<:AbstractMeasure, U<:AbstractMeasure)),
# which causes addRelations to skip defining specific abstract-type methods like *(AbstractLength, AbstractLength).
# This checks for an exact non-parametric signature only.
function hasExactMethod(f, types)
  target = Tuple{typeof(f), types...}
  return any(m -> m.sig == target, methods(f))
end

"""
  `getDimensions(x) -> Dict{DataType,Int}`

  Returns the dimension map for a named measure type.  Catchall overloads this in Catchall.jl.
"""
getDimensions(x::T) where {T<:AbstractMeasure} = allUnitTypes[T].dimensions

# Flattens a left-associative binary-op expression into parallel ops and type-symbol vectors.
# E.g., /(/(*(A, B), C), D) → ([:*, :/, :/], [:A, :B, :C, :D])
function flattenRelationExpr(expr)
  ops = Symbol[]
  typeSyms = Any[]
  function walk(e)
    if e isa Symbol || e isa Number
      push!(typeSyms, e)
    elseif e isa Expr && e.head == :call
      walk(e.args[2])
      push!(ops, Symbol(e.args[1]))
      push!(typeSyms, e.args[3])
    end
  end
  walk(expr)
  return ops, typeSyms
end

"""
  `macro relateMeasures(relation)`

  Adds a multiplicative relationship between the left and right sides of the equation, allowing units to be multiplied and divided with consistent units.
  All types must already be defined; the right side is the resultant type.

  Single binary operations:
  ```
    @relateMeasures Meter*Newton = NewtonMeter
    @relateMeasures Newton/Meter2 = Pascal
    @relateMeasures 1/Second = Hertz   # inverse: sets Hertz dims to {AbstractTime=>-1}
  ```

  Compound expressions with multiple `*` and `/` are also supported.  Intermediate types are
  created automatically, named by concatenating type names (`*`) or inserting "Per" (`/`):
  ```
    @makeBaseMeasure Force Newton "N"
    @relateMeasures KiloGram*Meter/Second/Second = Newton
    # creates KiloGramMeter and KiloGramMeterPerSecond as intermediate types
  ```
"""
macro relateMeasures(relation)
  if length(relation.args) == 2
    operator = relation.args[1].args[1]
    lhs1     = relation.args[1].args[2]
    lhs2     = relation.args[1].args[3]
    TNM      = relation.args[2].args[2]

    # Special case: 1/X = Y  (inverse / reciprocal relation)
    if isa(lhs1, Number) && lhs1 == 1 && (operator == :/ || operator == /)
      TX = lhs2
      TY = TNM
      return esc(quote
        UnitTypes.addInverseRelation($TX, $TY, @__MODULE__)
      end)
    end

    # Compound case: lhs1 is itself a nested expression (more than one binary operation).
    # Evaluate all type symbols at macro-expansion time to compute intermediate dims/abbrevs,
    # then generate inline type-creation + addRelations code (avoids Julia 1.12 world-age issues).
    if lhs1 isa Expr
      ops, typeSyms = flattenRelationExpr(relation.args[1])
      typeVals = [__module__.eval(s) for s in typeSyms]
      currentDims = allUnitTypes[typeVals[1]].dimensions
      currentAbbr = allUnitTypes[typeVals[1]].abbreviation
      currentTypeSym = typeSyms[1]
      allStmts = Expr[]
      for i in 1:length(ops)
        op = ops[i]
        nextVal = typeVals[i+1]
        nextSym = typeSyms[i+1]
        nextDims = allUnitTypes[getBaseType(nextVal)].dimensions
        nextAbbr = allUnitTypes[nextVal].abbreviation
        newDims = mergeBaseDimensions(currentDims, nextDims, op == :* ? 1 : -1)
        if i == length(ops)
          push!(allStmts, quote
            UnitTypes.addRelations($(QuoteNode(op)), $currentTypeSym, $nextSym, $TNM, @__MODULE__)
          end)
        else
          interNameStr = op == :* ? (string(currentTypeSym) * string(nextSym)) : (string(currentTypeSym) * "Per" * string(nextSym))
          interName = Symbol(interNameStr)
          interAbstractName = Symbol("Abstract" * interNameStr)
          newAbbr = op == :* ? (currentAbbr * "*" * nextAbbr) : (currentAbbr * "/" * nextAbbr)
          dimPairs = [:($(nameof(k)) => $v) for (k, v) in newDims]
          push!(allStmts, quote
            if !isdefined(@__MODULE__, $(QuoteNode(interName)))
              abstract type $interAbstractName <: UnitTypes.AbstractMeasure end
              export $interAbstractName
              struct $interName <: $interAbstractName
                value::Float64
              end
              $interName(x::T where T<:$interAbstractName) = $interName(UnitTypes.allUnitTypes[typeof(x)].toBase(x.value))
              export $interName
              UnitTypes.setUnitType!(@__MODULE__, $interName, UnitTypes.UnitTypeAttributes($interAbstractName, $interName, x->x, x->x, $newAbbr, false, Dict{DataType,Int}($(dimPairs...))))
              UnitTypes.makeSelfConversion($interName, @__MODULE__)
            end
            UnitTypes.addRelations($(QuoteNode(op)), $currentTypeSym, $nextSym, $interName, @__MODULE__)
          end)
          currentDims = newDims
          currentAbbr = newAbbr
          currentTypeSym = interName
        end
      end
      return esc(Expr(:block, allStmts...))
    end

    TM = lhs1
    TN = lhs2
    operator = Symbol(operator)
    qts = [quote (
      UnitTypes.addRelations($operator, $TM, $TN, $TNM, @__MODULE__)
      ) end]
    return esc(Expr(:block, qts...))
  else
    throw(ArgumentError("@relateMeasures given incorrect format"))
  end
end

@testitem "relateMeasures" begin
  @makeBaseMeasure LengthTest MeterT "mT"
  @makeBaseMeasure AreaTest Meter2T "m2T"
  @relateMeasures MeterT*MeterT = Meter2T
  @makeMeasure 1e-3 MeterT = 1 MilliMeterT "mmT"

  # @show which(Base.:*, (MilliMeterT, MilliMeterT))
  # @show which(Base.:*, (MilliMeterT, MeterT))
  # @show which(Base.:*, (MeterT, MilliMeterT))

  # multiplicative same
  @test MeterT(2)*MeterT(3) ≈ Meter2T(6)
  @test Meter2T(1) / MeterT(1) ≈ MeterT(1)
  @test MeterT(2)*MilliMeterT(3) ≈ Meter2T(6e-3)
  @test MilliMeterT(2)*MeterT(3) ≈ Meter2T(6e-3)

  # multiplicative different
  @makeBaseMeasure TorqueTest NewtonMeterT "NMT"
  @makeBaseMeasure ForceTest NewtonT "NT"
  @relateMeasures NewtonT*MeterT = NewtonMeterT
  @test NewtonT(2) * MeterT(3) ≈ NewtonMeterT(6) # as defined
  @test MeterT(2) * NewtonT(3) ≈ NewtonMeterT(6) # swapped
  @test NewtonMeterT(6) / MeterT(2) ≈ NewtonT(3)
  @test NewtonMeterT(6) / NewtonT(2) ≈ MeterT(3)
  
  # sqrt
  @test sqrt(Meter2T(4)) ≈ MeterT(2)

  # division 
  @makeBaseMeasure PressureTest PascalT "PaT"
  @relateMeasures NewtonT / Meter2T = PascalT
  @test NewtonT(6)/Meter2T(2) ≈ PascalT(3)
  @test PascalT(3)*Meter2T(2) ≈ NewtonT(6)
  @test Meter2T(2)*PascalT(3) ≈ NewtonT(6)

  #non-operator
  # @test_throws ArgumentError macroexpand(@__MODULE__, :( @relateMeasures MeterT Meter2T = NewtonT  )) # missing operator
  # @test_throws ArgumentError macroexpand(@__MODULE__, :( @relateMeasures MeterT & Meter2T = NewtonT  )) # operator is not defined on this

  # coefficient of thermal expansion?, to check with affine unit:
end

@testitem "@relateMeasures compound expressions" begin
  @makeBaseMeasure MassC KiloGramC "kgC"
  @makeBaseMeasure LengthC MeterC "mC"
  @makeBaseMeasure TimeC SecondC "sC"
  @makeBaseMeasure ForceC NewtonC "NC"

  @relateMeasures KiloGramC*MeterC/SecondC/SecondC = NewtonC

  @testset "intermediate types created" begin
    @test isdefined(@__MODULE__, :KiloGramCMeterC)
    @test isdefined(@__MODULE__, :KiloGramCMeterCPerSecondC)
    @test haskey(UnitTypes.allUnitTypes, KiloGramCMeterC)
    @test haskey(UnitTypes.allUnitTypes, KiloGramCMeterCPerSecondC)
    @test KiloGramC(1)*MeterC(2)/SecondC(3)/SecondC(4) isa NewtonC
    @test MeterC(2)*KiloGramC(1)/SecondC(3)/SecondC(4) isa NewtonC
    # @test 1/SecondC(4)*MeterC(2)*KiloGramC(1)/SecondC(3) isa NewtonC
  end

  @testset "intermediate abbreviations" begin
    @test UnitTypes.allUnitTypes[KiloGramCMeterC].abbreviation == "kgC*mC"
    @test UnitTypes.allUnitTypes[KiloGramCMeterCPerSecondC].abbreviation == "kgC*mC/sC"
  end

  @testset "compound arithmetic resolves to named type" begin
    @test KiloGramC(1)*MeterC(1)/SecondC(1)/SecondC(1) isa NewtonC
    @test KiloGramC(1)*MeterC(1)/SecondC(1)/SecondC(1) ≈ NewtonC(1)
    @test KiloGramC(2)*MeterC(3)/SecondC(2)/SecondC(1) ≈ NewtonC(3)
  end

  @testset "result type dimension map" begin
    @test UnitTypes.allUnitTypes[NewtonC].dimensions[AbstractMassC] == 1
    @test UnitTypes.allUnitTypes[NewtonC].dimensions[AbstractLengthC] == 1
    @test UnitTypes.allUnitTypes[NewtonC].dimensions[AbstractTimeC] == -2
  end
end

"""
  `addInverseRelation(TX, TY, mod)`

  Establishes that `TY = 1/TX` (and `TX = 1/TY`):
  - defines `Base.:/(n::Number, x::AbstractTX) = baseY(n/toBaseFloat(x))` and the reverse
  - sets TY's dimension map to the element-wise negation of TX's dimension map
"""
function addInverseRelation(TX, TY, mod=@__MODULE__)
  superX = supertype(TX)
  superY = supertype(TY)
  baseX  = getBaseType(TX)
  baseY  = getBaseType(TY)

  mod.eval(quote
    if !hasmethod(Base.:/, (Number, $superX))
      Base.:/(n::Number, x::$superX) = $baseY(n / UnitTypes.toBaseFloat(x))
    end
    if !hasmethod(Base.:/, (Number, $superY))
      Base.:/(n::Number, y::$superY) = $baseX(n / UnitTypes.toBaseFloat(y))
    end
  end)

  # TY's dimensions = inverse of TX's dimensions
  dimsY = mergeBaseDimensions(Dict{DataType,Int}(), allUnitTypes[baseX].dimensions, -1)
  uta = allUnitTypes[baseY]
  setUnitType!(mod, baseY, UnitTypeAttributes(uta.abstract, uta.base, uta.toBase, uta.fromBase, uta.abbreviation, uta.isAffine, dimsY))
  if haskey(abstractToSI, superX)
    setAbstractToSI!(mod, superY, -abstractToSI[superX])
  end
end

"""
  `registerPower(abstractType, n, baseResultType, mod)`

  Records that values of `abstractType` raised to the integer power `n` resolve to
  `baseResultType`, then evals a zero-alloc `Base.literal_pow` method for every concrete
  subtype currently registered under `abstractType`.  Concrete subtypes defined later get
  their method from the power-conversion block inside `makeJointConversions`.
"""
function registerPower(abstractType::DataType, n::Int, baseResultType::DataType, mod)
  setPowerType!(mod, (abstractType, n), baseResultType)
  fromBase = allUnitTypes[baseResultType].fromBase
  valN = Val{n}
  for (T, uta) in allUnitTypes
    supertype(T) == abstractType || continue
    toBase = uta.toBase
    mod.eval(quote
      if !UnitTypes.hasExactMethod(Base.literal_pow, (typeof(^), $T, $valN))
        Base.literal_pow(::typeof(^), x::$T, ::$valN) = $baseResultType($fromBase($toBase(x.value)^$n))
      end
    end)
  end
end

"""
  `relationScale(operator, TM, TN, TNM)::Float64`

  Returns the factor k relating base values in the relation TM <operator> TN = TNM, such that base(TNM) = k * base(TM) <operator> base(TN).
  k is 1 when the base types are mutually consistent, as in Newton*Meter = NewtonMeter, and differs when they are not, as in Dollar/Foot = DollarPerFoot, where DollarPerFoot is a base type but Foot is not.
  Affine types have no multiplicative scale and return 1.
"""
function relationScale(operator, TM, TN, TNM)::Float64
  utaM = allUnitTypes[TM]
  utaN = allUnitTypes[TN]
  utaNM = allUnitTypes[TNM]
  (utaM.isAffine || utaN.isAffine || utaNM.isAffine) && return 1.0
  a = Float64(utaM.toBase(1.0))
  b = Float64(utaN.toBase(1.0))
  c = Float64(utaNM.toBase(1.0))
  if operator == :* || operator == *
    return c / (a * b)
  elseif operator == :/ || operator == /
    return c * b / a
  end
  throw(ArgumentError("Operator $operator unknown"))
end
@testitem "relationScale" begin
  @test UnitTypes.relationScale(:*, Newton, Meter, NewtonMeter) == 1
  @test UnitTypes.relationScale(:/, Newton, Meter2, Pascal) == 1
  @makeBaseMeasure ValueRS DollarRS "\$RS"
  @makeBaseMeasure LinearValueRS DollarPerFootRS "\$RS/ft"
  @test UnitTypes.relationScale(:/, DollarRS, Foot, DollarPerFootRS) ≈ 0.3048
end

"""
  `addRelations(operator, TM, TN, TNM, mod=@__MODULE__)`

  Adds */ relations between the given UnitTypes by eval()ing in the given module.
  The arguments are such that TM <operator> TN = TNM.
  The generated methods operate on base values, scaled by `relationScale` so that the relation holds in the given units even when the base types are not mutually consistent, as in `Dollar/Foot = DollarPerFoot` where the base length is Meter.
"""
function addRelations(operator, TM, TN, TNM, mod=@__MODULE__)
  superM = supertype(TM) # these are abstract
  superN = supertype(TN)
  superNM = supertype(TNM)
  baseM = getBaseType(TM)
  baseN = getBaseType(TN)
  baseNM = getBaseType(TNM)
  k = relationScale(operator, TM, TN, TNM)

  if operator==:* || operator==*
    mod.eval( quote
      if !UnitTypes.hasExactMethod(Base.:*, ($superM, $superN))
        Base.:*(x::$superM, y::$superN) = $baseNM( $k * convert($baseM, x).value * convert($baseN,y).value) # ensure the operation is defined for the base units, in case the relation was not given in base: ft*lbs = Nm
      end
      if !UnitTypes.hasExactMethod(Base.:*, ($superN, $superM))
        Base.:*(x::$superN, y::$superM) = $baseNM( $k * convert($baseN, x).value * convert($baseM,y).value)
      end

      if !UnitTypes.hasExactMethod(Base.:/, ($superNM, $superM))
        Base.:/(x::$superNM, y::$superM) = $baseN( convert($baseNM,x).value / ($k * convert($baseM,y).value) )
      end
      if !UnitTypes.hasExactMethod(Base.:/, ($superNM, $superN))
        Base.:/(x::$superNM, y::$superN) = $baseM( convert($baseNM,x).value / ($k * convert($baseN,y).value) )
      end

      if $TM == $TN
        Base.sqrt(x::$TNM) = $TM( sqrt(x.value) ) # I can define sqrt(m^2) -> m, but I cannot define x^0.5 b/c the exponent might not lead to a known or integer unit..
      end
    end)
    # update result type's dimension signature from its factor types
    dimsNM = mergeBaseDimensions(allUnitTypes[baseM].dimensions, allUnitTypes[baseN].dimensions, 1)
    uta = allUnitTypes[baseNM]
    setUnitType!(mod, baseNM, UnitTypeAttributes(uta.abstract, uta.base, uta.toBase, uta.fromBase, uta.abbreviation, uta.isAffine, dimsNM))
    # propagate SI base dimensions for the result's abstract type
    if haskey(abstractToSI, superM) && haskey(abstractToSI, superN)
      setAbstractToSI!(mod, superNM, abstractToSI[superM] + abstractToSI[superN])
    end

    # register power relations for zero-alloc literal_pow dispatch; registerPower assumes base-consistent types, so skip scaled relations
    if k != 1
    elseif TM == TN
      # direct square: TM^2 = TNM
      registerPower(superM, 2, baseNM, mod)
    else
      # chain detection: if TM = TN^k (from powerTypes), then TN^(k+1) = TNM
      for ((absT, k), powerBase) in powerTypes
        if absT == superN && powerBase == baseM
          registerPower(superN, k + 1, baseNM, mod)
          break
        end
      end
    end

  elseif operator==:/ || operator==/ # as in pressure: N/m^2 = Pa
    mod.eval(quote
      if !UnitTypes.hasExactMethod(Base.:/, ($superM, $superN))
        Base.:/(x::$superM, y::$superN) = $baseNM( $k * convert($baseM, x).value / convert($baseN,y).value ) # F/m2 = Pa
      end
      if !UnitTypes.hasExactMethod(Base.:/, ($superM, $superNM))
        Base.:/(x::$superM, y::$superNM) = $baseN( $k * convert($baseM,x).value / convert($baseNM,y).value ) # N / Pa = m2
      end
      if !UnitTypes.hasExactMethod(Base.:*, ($superN, $superNM))
        Base.:*(x::$superN, y::$superNM) = $baseM( convert($baseN,x).value * convert($baseNM,y).value / $k ) # m2 * Pa = N
      end
      if !UnitTypes.hasExactMethod(Base.:*, ($superNM, $superN))
        Base.:*(x::$superNM, y::$superN) = $baseM( convert($baseNM,x).value * convert($baseN,y).value / $k ) # Pa * m2 = N
      end

    end)
    # update result type's dimension signature: TNM = TM / TN
    dimsNM = mergeBaseDimensions(allUnitTypes[baseM].dimensions, allUnitTypes[baseN].dimensions, -1)
    uta = allUnitTypes[baseNM]
    setUnitType!(mod, baseNM, UnitTypeAttributes(uta.abstract, uta.base, uta.toBase, uta.fromBase, uta.abbreviation, uta.isAffine, dimsNM))
    # propagate SI base dimensions for the result's abstract type
    if haskey(abstractToSI, superM) && haskey(abstractToSI, superN)
      setAbstractToSI!(mod, superNM, abstractToSI[superM] - abstractToSI[superN])
    end
  else
    throw(ArgumentError("Operator $operator unknown, @relateMeasures accepts only multiplicative measures in the format: @relateMeasures Meter*Newton=NewtonMeter"))
  end
end
@testitem "addRelations division form" begin
  # Newton/Meter2=Pascal defines N/m2 = Pa, N/Pa = m2, m2*Pa = N, and Pa*m2 = N
  @test Newton(6) / Meter2(3) ≈ Pascal(2)
  @test Newton(6) / Pascal(2) ≈ Meter2(3)
  @test Meter2(3) * Pascal(2) ≈ Newton(6)
  @test Pascal(2) * Meter2(3) ≈ Newton(6)
  @test Newton(2) * Pascal(3) isa Catchall # regression: was Meter2
  @test Pascal(3) * Newton(2) isa Catchall # regression: was a MethodError
end
@testitem "addRelations with non-base relation units" begin
  # DollarPerFootAR is a base type but Foot is not, so the relation must be honored in feet, not meters
  @makeBaseMeasure ValueAR DollarAR "\$AR"
  @makeBaseMeasure LinearValueAR DollarPerFootAR "\$AR/ft"
  @relateMeasures DollarAR/Foot = DollarPerFootAR
  @test DollarAR(6) / Foot(2) ≈ DollarPerFootAR(3)
  @test isapprox(DollarAR(6) / Meter(2), DollarPerFootAR(3 * 0.3048), rtol=1e-12)
  @test Foot(2) * DollarPerFootAR(3) ≈ DollarAR(6)
  @test DollarPerFootAR(3) * Foot(2) ≈ DollarAR(6)
  @test DollarAR(6) / DollarPerFootAR(3) ≈ Foot(2)
  @test isapprox((347.25u"mm"*4 + 1459u"mm"*2) * DollarPerFootAR(2.79), DollarAR(4307 / 304.8 * 2.79), rtol=1e-12)
end

"""
  `measure2String(m::AbstractMeasure)::String`

  Returns a string representing measure `m` in the format "1.23mm".
"""
function measure2String(m::AbstractMeasure)::String
  # return @sprintf("%3.3f []", m)
  return "$(m.value)$(abbreviation(m))"
end
@testitem "Measure measure2string()" begin
  @makeBaseMeasure LengthT MeterT "mT"
  @test UnitTypes.measure2String(MeterT(3.4)) == "3.4mT"
  @test string(MeterT(3.4)) == "3.4mT"
end

"""
  `Base.show(io::IO, m::AbstractMeasure)`

  @show functionality for Measures via `measure2String()`.
"""
function Base.show(io::IO, m::AbstractMeasure)
  print(io, measure2String(m))
end

"""
  `getBaseType(mtype::DataType) :: DataType`
  Returns the base type of some child type, so getBaseType(MilliMeter) returns Meter.
"""
function getBaseType(mtype::DataType) :: DataType
  ret = UnitTypes.allUnitTypes[mtype].base
  # println("getBase: ", mtype, " -> ", ret)
  return ret
end
@testitem "getBaseType" begin
  @makeBaseMeasure LengthT MeterT "mT"
  @test UnitTypes.getBaseType( MeterT ) == MeterT

  @makeMeasure 1e-2 MeterT = 1 CentiMeterT "cmT"
  @test UnitTypes.getBaseType( CentiMeterT ) == MeterT
end

"""
  `toBaseFloat(m::AbstractMeasure) :: Float64`

  Returns measure `m` as a float in the base unit.
""" 
function toBaseFloat(m::AbstractMeasure) :: Float64
  return UnitTypes.allUnitTypes[typeof(m)].toBase(m.value)
end
@testitem "toBaseFloat" begin
  @makeBaseMeasure LengthT MeterT "mT"
  @makeMeasure (x->x/100) MeterT = (x->x*100) CentiMeterT "cmT"
  @makeMeasure (x->x*1000) MeterT = (x->x/1000) KiloMeterT "kmT"

  @test toBaseFloat(CentiMeterT(100)) ≈ 1
  @test toBaseFloat(KiloMeterT(1)) ≈ 1000
end

"""
  `sameUnitValue(y, x)`

  Returns x's value expressed in y's unit, throwing an ArgumentError if the measures differ in dimension.
  Used by two-argument functions such as atan(y, x) that operate on raw values; the Catchall overload is in Catchall.jl.
"""
function sameUnitValue(y::T, x::U) where {T<:AbstractMeasure, U<:AbstractMeasure}
  supertype(T) == supertype(U) || throw(ArgumentError("Measures must share the same dimension, given $T and $U"))
  return convert(T, x).value
end
@testitem "sameUnitValue" begin
  @test UnitTypes.sameUnitValue(Meter(1), MilliMeter(500)) ≈ 0.5
  @test UnitTypes.sameUnitValue(MilliMeter(1), Meter(0.5)) ≈ 500
  @test_throws ArgumentError UnitTypes.sameUnitValue(Meter(1), Second(1))
end

"""
  `macro u_str(unit::String)`

  Macro to provide the 1.2u"cm" inline unit assignment.
  ```
  a = 1.2u"cm" 
  ```

  This works by looking up the unit string in `allUnitTypes` and returning the corresponding type.
  See https://docs.julialang.org/en/v1/manual/metaprogramming/#meta-non-standard-string-literals
"""
macro u_str(unit::String)
  aut = filter( pairKV -> last(pairKV).abbreviation == unit, UnitTypes.allUnitTypes) # last(pairKV) == value == UnitTypeAttributes).abbreviation ==unit
  if !isempty(aut)
    b = first(first(aut))(1) # MeterT(1)
    return b
  end
  result = UnitTypes.parseCatchall(unit) # defined in Catchall.jl, loaded after this file
  result !== nothing && return result
  @warn "did not find $unit in `allUnitTypes` and could not parse as compound unit expression"
end
@testitem "u_str" begin
  @makeBaseMeasure UStrTest UsT "usT"
  @test isa(1u"usT", UsT) 
end


"""
`displayInUnits([io::IO], x::AbstractMeasure, units::Type{<:AbstractMeasure}...)`

Prints the measure `x` converted to each of `units`, joined by " == ", as in `displayInUnits(Meter(1.5), MilliMeter, Inch)` printing "1500.00mm == 59.06in".
Throws an ArgumentError if a unit does not measure the same quantity as `x`.
"""
function displayInUnits(io::IO, x::T, units::Type{<:AbstractMeasure}...) where T<:AbstractMeasure
  abstractT = allUnitTypes[T].abstract
  strs = String[]
  for U in units
    allUnitTypes[U].abstract == abstractT || throw(ArgumentError("$U is not a $abstractT"))
    push!(strs, @sprintf("%3.2f%s", convert(U, x).value, allUnitTypes[U].abbreviation))
  end
  println(io, join(strs, " == "))
  return nothing
end
displayInUnits(x::AbstractMeasure, units::Type{<:AbstractMeasure}...) = displayInUnits(stdout, x, units...)
@testitem "displayInUnits" begin
  inUnits(x, units...) = sprint(io -> displayInUnits(io, x, units...))
  @test inUnits(Meter(1.5), MilliMeter, Inch) == "1500.00mm == 59.06in\n"
  @test inUnits(Meter(1.5), Meter) == "1.50m\n"
  @test inUnits(Meter(1.5)) == "\n"
  @test inUnits(Degree(180), Radian) == "3.14rad\n"
  @test inUnits(KiloGram(1), Gram, PoundMass) == "1000.00g == 2.20lbm\n"
  @test_throws ArgumentError inUnits(Meter(1), Second)
  @test_throws ArgumentError inUnits(Meter(1), MilliMeter, KiloGram)
  @test isnothing(redirect_stdout(devnull) do; displayInUnits(Meter(1), MilliMeter); end)
end
