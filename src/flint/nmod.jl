###############################################################################
#
#   nmod.jl : Nemo nmod (integers modulo small n)
#
###############################################################################

###############################################################################
#
#   Type and parent object methods
#
###############################################################################

parent_type(::Type{zzModRingElem}) = zzModRing

elem_type(::Type{zzModRing}) = zzModRingElem

base_ring_type(::Type{zzModRing}) = ZZRing

base_ring(a::zzModRing) = ZZ

parent(a::zzModRingElem) = a.parent

###############################################################################
#
#   Basic manipulation
#
###############################################################################

function Base.hash(a::zzModRingElem, h::UInt)
  b = 0x1812aa3492cbf4d9%UInt
  return xor(hash(data(a), h), b)
end

lift(a::zzModRingElem) = ZZRingElem(data(a))
lift(::ZZRing, a::zzModRingElem) = lift(a)
(::ZZRing)(a::zzModRingElem) = lift(a)
ZZRingElem(a::zzModRingElem) = lift(a)

function zero(R::zzModRing)
  return zzModRingElem(UInt(0), R)
end

function one(R::zzModRing)
  if is_trivial(R)
    return zzModRingElem(UInt(0), R)
  else
    return zzModRingElem(UInt(1), R)
  end
end

iszero(a::zzModRingElem) = iszero(data(a))

isone(a::zzModRingElem) = is_trivial(parent(a)) || isone(data(a))

modulus(R::zzModRing) = R.n

order(R::zzModRing) = ZZRingElem(modulus(R))

function krull_dim(R::zzModRing)
  is_trivial(R) && return -inf
  return 0
end

is_noetherian(::zzModRing) = true

characteristic(R::zzModRing) = ZZRingElem(modulus(R))

is_trivial(a::zzModRing) = isone(modulus(a))

function deepcopy_internal(a::zzModRingElem, dict::IdDict)
  R = parent(a)
  return zzModRingElem(deepcopy(data(a)), R)
end

###############################################################################
#
#   Canonicalisation
#
###############################################################################

function canonical_unit(x::zzModRingElem)
  #the simple return x does not work
  # - if x == 0, this is not a unit
  # - if R is not a field....
  if iszero(x)
    return parent(x)(0)
  end
  g = gcd(modulus(x), data(x))
  u = divexact(data(x), g)
  a, b = ppio(modulus(x), u)
  if isone(a)
    r = u
  elseif isone(b)
    r = b
  else
    r = crt(ZZRingElem(1), ZZRingElem(a), ZZRingElem(u), ZZRingElem(b))
  end
  return parent(x)(r)
end

###############################################################################
#
#   AbstractString I/O
#
###############################################################################

function show(io::IO, R::zzModRing)
  @show_name(io, R)
  @show_special(io, R)
  if is_terse(io)
    io = pretty(io)
    print(io, LowercaseOff(), "ZZ/($(signed(widen(R.n))))")
  else
    print(io, "Integers modulo ", signed(widen(modulus(R))))
  end
end

function expressify(a::zzModRingElem; context = nothing)
  return a.data
end

function show(io::IO, a::zzModRingElem)
  print(io, signed(widen(data(a))))
end

function Base.alignment(io::IO, a::zzModRingElem)
  return (Base.alignment_from_show(io, a), 0)
end

###############################################################################
#
#   Unary operations
#
###############################################################################

function -(x::zzModRingElem)
  if iszero(x)
    return deepcopy(x)
  else
    R = parent(x)
    return zzModRingElem(modulus(R) - data(x), R)
  end
end

###############################################################################
#
#   Binary operations
#
###############################################################################

function +(x::zzModRingElem, y::zzModRingElem)
  check_parent(x, y)
  R = parent(x)
  n = modulus(R)
  d = data(x) + data(y) - n
  if d > data(x)
    return zzModRingElem(d + n, R)
  else
    return zzModRingElem(d, R)
  end
end

function -(x::zzModRingElem, y::zzModRingElem)
  check_parent(x, y)
  R = parent(x)
  n = modulus(R)
  d = data(x) - data(y)
  if d > data(x)
    return zzModRingElem(d + n, R)
  else
    return zzModRingElem(d, R)
  end
end

nmod_t(R::Union{zzModRing, fpField}) = nmod_t(R.n, R.ninv, R.norm)

function nmod_t(n::UInt)
  m = Ref{nmod_t}()
  @ccall libflint.nmod_init(m::Ref{nmod_t}, n::UInt)::Nothing
  return m[]
end

# The reduction step of flint's n_mod2_preinv and n_mulmod_preinv: the
# two-limb number (u1, u0) mod n_norm, for n_norm with its top bit set,
# u1 < n_norm, and ninv = n_preinvert_limb(n_norm)
@inline function _ll_mod_preinv_norm(u1::UInt, u0::UInt, n_norm::UInt, ninv::UInt)
  bits = 8 * sizeof(UInt)

  # q = (q1, q0) approximates (u1, u0) * 2^bits / n_norm via q = u1 * ninv + (u1, u0)
  prod = widemul(ninv, u1)
  q1 = (prod >> bits) % UInt
  q0 = prod % UInt
  q0 += u0
  q1 = q1 + u1 + (q0 < u0)

  # candidate remainder, off by at most one correction step
  r = u0 - (q1 + 1) * n_norm
  if r > q0
    r += n_norm
  end

  return r < n_norm ? r : r - n_norm
end

# As _ll_mod_preinv_norm, with the corrections as branches: the first is taken
# almost always, the second almost never. A call on the rare side keeps the
# compiler from turning a branch back into a select.
@inline function _ll_mod_preinv_norm_branched(u1::UInt, u0::UInt, n_norm::UInt, ninv::UInt)
  bits = 8 * sizeof(UInt)

  prod = widemul(ninv, u1)
  q1 = (prod >> bits) % UInt
  q0 = prod % UInt
  q0 += u0
  q1 = q1 + u1 + (q0 < u0)

  r = u0 - (q1 + 1) * n_norm
  r = r > q0 ? r + n_norm : _identity_rare(r)
  return r < n_norm ? r : _sub_rare(r, n_norm)
end

@noinline _identity_rare(r::UInt) = r
@noinline _sub_rare(r::UInt, n::UInt) = r - n

# ni needs to be an 'inverse' of n computing using :n_preinvert_limb in flint
function mulmod(a::UInt, b::UInt, n::UInt, ni::UInt)
  return @ccall libflint.n_mulmod2_preinv(a::UInt, b::UInt, n::UInt, ni::UInt)::UInt
end

# a mod n, with ninv as above; Julia port of flint's n_mod2_preinv, so that
# callers can inline the reduction instead of paying for a ccall
@inline function mod2_preinv(a::UInt, n::UInt, ninv::UInt)
  @assert !iszero(n)

  bits = 8 * sizeof(UInt)
  norm = leading_zeros(n)

  # split a << norm into two limbs (u1, u0); a >> bits is a well-defined 0 in Julia
  u1 = a >> (bits - norm)
  u0 = a << norm

  return _ll_mod_preinv_norm(u1, u0, n << norm, ninv) >> norm
end

# a * b mod R.n for a, b < R.n; Julia port of flint's n_mulmod_preinv, which
# takes the residues and the modulus shifted left by R.norm
@inline function _mulmod(a::UInt, b::UInt, R::Union{zzModRing, fpField})
  bits = 8 * sizeof(UInt)
  s = R.norm

  # (a * b) << s as two limbs (p1, p0); p1 < modulus(R) since a << s < 2^bits.
  # Shifting a rather than b keeps the shift out of the dependency chain of
  # y = x * y, measured 8% faster there.
  prod = widemul(a << s, b)
  p1 = (prod >> bits) % UInt
  p0 = prod % UInt

  return _ll_mod_preinv_norm_branched(p1, p0, modulus(R) << s, R.ninv) >> s
end

function *(x::zzModRingElem, y::zzModRingElem)
  check_parent(x, y)
  R = parent(x)
  d = _mulmod(data(x), data(y), R)
  return zzModRingElem(d, R)
end

###############################################################################
#
#   Ad hoc binary operators
#
###############################################################################

function *(x::Integer, y::zzModRingElem)
  R = parent(y)
  return R(widen(x)*signed(widen(data(y))))
end

*(x::zzModRingElem, y::Integer) = y*x

function *(x::Int, y::zzModRingElem)
  R = parent(y)
  if x < 0
    d = mulmod(reinterpret(UInt, -x), data(y), modulus(R), R.ninv)
    return -zzModRingElem(d, R)
  else
    d = mulmod(UInt(x), data(y), modulus(R), R.ninv)
    return zzModRingElem(d, R)
  end
end

*(x::zzModRingElem, y::Int) = y*x

function *(x::UInt, y::zzModRingElem)
  R = parent(y)
  d = mulmod(x, data(y), modulus(R), R.ninv)
  return zzModRingElem(d, R)
end

*(x::zzModRingElem, y::UInt) = y*x

+(x::zzModRingElem, y::Integer) = x + parent(x)(y)

+(x::Integer, y::zzModRingElem) = y + x

-(x::zzModRingElem, y::Integer) = x - parent(x)(y)

-(x::Integer, y::zzModRingElem) = parent(y)(x) - y

###############################################################################
#
#   Powering
#
###############################################################################

function ^(x::zzModRingElem, y::Int)
  R = parent(x)
  if y < 0
    x = inv(x)
    y = -y
  end
  d = @ccall libflint.nmod_pow_ui(data(x)::UInt, unsigned(y)::UInt, nmod_t(R)::nmod_t)::UInt
  return zzModRingElem(d, R)
end

###############################################################################
#
#   Comparison
#
###############################################################################

function ==(x::zzModRingElem, y::zzModRingElem)
  check_parent(x, y)
  return data(x) == data(y)
end

###############################################################################
#
#   Ad hoc comparison
#
###############################################################################

==(x::zzModRingElem, y::Integer) = x == parent(x)(y)

==(x::Integer, y::zzModRingElem) = parent(y)(x) == y

==(x::zzModRingElem, y::ZZRingElem) = x == parent(x)(y)

==(x::ZZRingElem, y::zzModRingElem) = parent(y)(x) == y

###############################################################################
#
#   Inversion
#
###############################################################################

function inv(x::zzModRingElem)
  R = parent(x)
  (iszero(x) && !is_trivial(R)) && throw(DivideError())
  if is_trivial(R)
    return deepcopy(x)
  end
  #s = [UInt(0)]
  s = Ref{UInt}()
  g = @ccall libflint.n_gcdinv(s::Ptr{UInt}, data(x)::UInt, modulus(R)::UInt)::UInt
  !isone(g) && error("Impossible inverse in ", R)
  return zzModRingElem(s[], R)
end

###############################################################################
#
#   Exact division
#
###############################################################################

function divexact(x::zzModRingElem, y::zzModRingElem; check::Bool=true)
  check_parent(x, y)
  iszero(y) && !is_trivial(parent(y)) && throw(DivideError())
  fl, q = divides(x, y)
  if !fl
    error("Impossible inverse in ", parent(x))
  end
  return q
end

function divides(a::zzModRingElem, b::zzModRingElem)
  check_parent(a, b)
  if iszero(a)
    return true, a
  end
  A = data(a)
  B = data(b)
  R = parent(a)
  m = modulus(R)
  gb = gcd(B, m)
  q, r = divrem(A, gb)
  if !iszero(r)
    return false, b
  end
  ub = divexact(B, gb)
  # The Julia invmod function does not give the correct result for me
  b1 = @ccall libflint.n_invmod(ub::UInt, divexact(m, gb)::UInt)::UInt
  rr = R(q)*b1
  return true, rr
end

###############################################################################
#
#   GCD
#
###############################################################################

function gcd(x::zzModRingElem, y::zzModRingElem)
  check_parent(x, y)
  R = parent(x)
  d = gcd(gcd(data(x), modulus(R)), data(y))
  if d == modulus(R)
    return zzModRingElem(0, R)
  else
    return zzModRingElem(d, R)
  end
end

@doc raw"""
    gcdx(a::zzModRingElem, b::zzModRingElem)

Compute the extended gcd with the Euclidean structure inherited from
$\mathbb{Z}$.
"""
function gcdx(a::zzModRingElem, b::zzModRingElem)
  m = modulus(a)
  R = parent(a)
  g, u, v = gcdx(ZZRingElem(data(a)), ZZRingElem(data(b)))
  G, U, V = gcdx(g, ZZRingElem(m))
  return R(G), R(U)*R(u), R(U)*R(v)
end

###############################################################################
#
#   Unsafe functions
#
###############################################################################

# Since this data type is immutable, we can not do better for the unsafe ops
# than their default implementations.

###############################################################################
#
#   Random functions
#
###############################################################################

# define rand(::zzModRing)

Random.Sampler(::Type{RNG}, R::zzModRing, n::Random.Repetition) where {RNG<:AbstractRNG} =
Random.SamplerSimple(R, Random.Sampler(RNG, UInt(0):modulus(R) - 1, n))

rand(rng::AbstractRNG, R::Random.SamplerSimple{zzModRing}) = zzModRingElem(rand(rng, R.data), R[])

Random.gentype(::Type{zzModRing}) = elem_type(zzModRing)

###############################################################################
#
#   Conformance test element generation
#
###############################################################################

function ConformanceTests.generate_element(R::Nemo.zzModRing)
  return R(rand(Int))
end

###############################################################################
#
#   Promotions
#
###############################################################################

promote_rule(::Type{zzModRingElem}, ::Type{T}) where T <: Integer = zzModRingElem

promote_rule(::Type{zzModRingElem}, ::Type{ZZRingElem}) = zzModRingElem

###############################################################################
#
#   Parent object call overload
#
###############################################################################

function (R::zzModRing)()
  return zzModRingElem(UInt(0), R)
end

function (R::zzModRing)(a::Integer)
  n = modulus(R)
  d = a%signed(widen(n))
  if d < 0
    d += n
  end
  return zzModRingElem(UInt(d), R)
end

function (R::zzModRing)(a::Int)
  n = modulus(R)
  ninv = R.ninv
  if reinterpret(Int, n) > 0 && a < 0
    a %= Int(n)
  end
  d = reinterpret(UInt, a)
  if a < 0
    d += n
  end
  if d >= n
    d = mod2_preinv(d, n, ninv)
  end
  return zzModRingElem(d, R)
end

function (R::zzModRing)(a::UInt)
  n = modulus(R)
  ninv = R.ninv
  a = mod2_preinv(a, n, ninv)
  return zzModRingElem(a, R)
end

function (R::zzModRing)(a::ZZRingElem)
  d = @ccall libflint.fmpz_fdiv_ui(a::Ref{ZZRingElem}, modulus(R)::UInt)::UInt
  return zzModRingElem(d, R)
end

function (R::zzModRing)(a::Union{fpFieldElem, zzModRingElem, FpFieldElem, ZZModRingElem})
  S = parent(a)
  if S === R
    return a
  else
    is_divisible_by(modulus(S), modulus(R)) || error("incompatible parents")
    return R(data(a))
  end
end

###############################################################################
#
#   zzModRingElem constructor
#
###############################################################################

function residue_ring(R::ZZRing, n::Int; cached::Bool=true)
  # Modulus of zero cannot be supported. E.g. FLINT library could not be expected to
  # do matrices over Z/0 using a Z/nZ type. The former is multiprecision, the latter not.
  n <= 0 && throw(DomainError(n, "Modulus must be positive"))
  S = zzModRing(UInt(n), cached)
  f = Generic.EuclideanRingResidueMap(R, S)
  return S, f
end

function residue_ring(R::ZZRing, n::UInt; cached::Bool=true)
  S = zzModRing(n, cached)
  f = Generic.EuclideanRingResidueMap(R, S)
  return S, f
end

###############################################################################
#
#   Iterator interface
#
###############################################################################

Base.iterate(R::zzModRing) = (zero(R), zero(UInt))

function Base.iterate(R::zzModRing, st::UInt)
  if st == modulus(R) - 1
    return nothing
  end

  return R(st + 1), st + 1
end

Base.IteratorEltype(::Type{zzModRing}) = Base.HasEltype()
Base.eltype(::Type{zzModRing}) = zzModRingElem

Base.IteratorSize(::Type{zzModRing}) = Base.HasLength()
Base.length(R::zzModRing) = R.n
