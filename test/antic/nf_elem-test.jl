@testset "AbsSimpleNumFieldElem.conformance_tests" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")
  ConformanceTests.test_Field_interface_recursive(K)
end

@testset "AbsSimpleNumFieldElem.constructors" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  @test elem_type(K) == AbsSimpleNumFieldElem
  @test elem_type(AbsSimpleNumField) == AbsSimpleNumFieldElem
  @test parent_type(AbsSimpleNumFieldElem) == AbsSimpleNumField
  @test defining_polynomial(K) == x^3 + 3x + 1

  @test isa(K, AbsSimpleNumField)

  a = K(123)

  @test isa(a, AbsSimpleNumFieldElem)

  b = K(a)

  @test isa(b, AbsSimpleNumFieldElem)

  c = K(ZZRingElem(12))

  @test isa(c, AbsSimpleNumFieldElem)

  d = K()

  @test isa(d, AbsSimpleNumFieldElem)

  f = K(QQFieldElem(2, 3))

  @test isa(f, AbsSimpleNumFieldElem)

  h = K(1//2)

  @test isa(h, AbsSimpleNumFieldElem)

  g = K(x^2 + 2x - 7)

  @test isa(g, AbsSimpleNumFieldElem)
end

@testset "AbsSimpleNumFieldElem.rand" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  for r in (1:9, -9:9, Int8(-9):Int8(9), UInt(1):UInt(9),
            big(-9):big(9), ZZ(-9):ZZ(9), Base.OneTo(9))
    test_rand(K, r) do z
      @test denominator(z) == 1
      @test all(i -> first(r) <= coeff(z, i) <= last(r), 0:degree(K) - 1)
    end
  end

  test_rand(K, 0:0) do z
    @test iszero(z)
  end
  @test rand(K, 3:3) == 3 + 3a + 3a^2

  for d in (2:9, -9:-2, Int8(2):Int8(9), big(2):big(9), ZZ(2):ZZ(9))
    test_rand(K, 1:1, d) do z
      @test denominator(z) in abs.(d)
      @test all(i -> coeff(z, i) == coeff(z, 0), 1:degree(K) - 1)
      @test (first(d) < 0 ? -1 : 1) * numerator(coeff(z, 0)) == 1
    end
  end

  test_rand(K, 0:0, 1:9) do z
    @test iszero(z)
  end
  @test rand(K, 3:3, 2:2) == (3 + 3a + 3a^2)//2

  rng = MersenneTwister(42)
  rng2 = copy(rng)
  @test rand(rng, K, -9:9, 1:9) == rand(rng2, K, -9:9)//rand(rng2, 1:9)

  @test_throws ArgumentError rand(K, 1:1, 0:0)
  @test_throws ArgumentError rand(make(K, 1:1, 0:0))
  @test_throws ArgumentError rand(K, 1:0)
  @test_throws ArgumentError rand(K, 1:9, 1:0)

  L, b = number_field(x - 2, "b")
  test_rand(L, -9:9) do z
    @test denominator(z) == 1
    @test -9 <= coeff(z, 0) <= 9
  end
  @test rand(L, 3:3) == L(3)
  @test rand(L, 3:3, 2:2) == L(3//2)
end

@testset "AbsSimpleNumFieldElem.printing" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")
  g = K(x^2 + 2x - 7)

  @test string(g) == "a^2 + 2*a - 7"
end

@testset "AbsSimpleNumFieldElem.fmpz_mat_conversions" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")
  M = matrix_space(ZZ, 1, 3)(0)

  M[1, 1] = 1
  M[1, 2] = 2
  M[1, 3] = 3

  @test Nemo.elem_from_mat_row(K, M, 1, ZZRingElem(5)) == (1 + 2*a + 3*a^2)//5

  b = (1 + a + 5*a^2)//3
  d = ZZRingElem()

  Nemo.elem_to_mat_row!(M, 1, d, b)

  @test d == 3
  @test M == matrix_space(ZZ, 1, 3)([1 1 5])
end

@testset "AbsSimpleNumFieldElem.fmpq_poly_conversion" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")
  RR, y = polynomial_ring(QQ, "y")

  @test R(a^2 + a) == x^2 + x
  @test lift(R, a^2 + a) == x^2 + x
  @test lift(RR, a^2 + a) == y^2 + y

  K, a = number_field(x^2 - 7, "a")

  @test R(a + 1) == x + 1

  K, a = number_field(x - 7, "a")

  @test R(a) == R(7)
end

@testset "AbsSimpleNumFieldElem.denominator" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  b = a//5

  @test denominator(b) == 5
end

@testset "AbsSimpleNumFieldElem.conversions" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  f = x^2 + 2x - 7

  @test R(K(f)) == f
end

@testset "AbsSimpleNumFieldElem.manipulation" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  d = K(x^2 + 2x - 7)

  @test iszero(zero(K))
  @test isone(one(K))
  @test is_gen(gen(K))

  @test deepcopy(d) == d

  @test coeff(d, 1) == 2
  @test coeff(d, 3) == 0
  @test_throws DomainError coeff(d, -1)

  @test degree(K) == 3

  @test !isinteger(d)
  @test !is_rational(d)
  @test isinteger(K(2))
  @test is_rational(K(2))
  @test !isinteger(K(1//2))
  @test is_rational(K(1//2))

  @test characteristic(K) == 0
end

@testset "AbsSimpleNumFieldElem.unary_ops" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  d = a^2 + 2a - 7

  @test -d == -a^2 - 2a + 7
end

@testset "AbsSimpleNumFieldElem.binary_ops" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  c = a^2 + 2a - 7
  d = 3a^2 - a + 1

  @test c + d == 4a^2 + a - 6

  @test c - d == -2a^2 + 3a - 8

  @test c*d == -31*a^2 - 9*a - 12
end

@testset "AbsSimpleNumFieldElem.adhoc_binary" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  d = 3a^2 - a + 1

  @test d + 3 == 3 + d
  @test d + ZZRingElem(3) == ZZRingElem(3) + d
  @test d + QQFieldElem(2, 3) == QQFieldElem(2, 3) + d
  @test d - 3 == -(3 - d)
  @test d - ZZRingElem(3) == -(ZZRingElem(3) - d)
  @test d - QQFieldElem(2, 3) == -(QQFieldElem(2, 3) - d)
  @test d*3 == 3d
  @test d*ZZRingElem(3) == ZZRingElem(3)*d
  @test d*QQFieldElem(2, 3) == QQFieldElem(2, 3)*d

  d = [-97, -95, -94, -93, -91, -89, -87, -86, -85, -83, -82, -79, -78, -77,
       -74, -73, -71, -70, -69, -67, -66, -65, -62, -61, -59, -58, -57, -55,
       -53, -51, -47, -46, -43, -42, -41, -39, -38, -37, -35, -34, -33, -31,
       -30, -29, -26, -23, -22, -21, -19, -17, -15, -14, -13, -11, -10, -7,
       -6, -5, -3, -2, 2, 3, 5, 6, 7, 10, 11, 13, 14, 15, 17, 19, 21, 22, 23,
       26, 29, 30, 31, 33, 34, 35, 37, 38, 39, 41, 42, 43, 46, 47, 51, 53, 55,
       57, 58, 59, 61, 62, 65, 66, 67, 69, 70, 71, 73, 74, 77, 78, 79, 82, 83,
       85, 86, 87, 89, 91, 93, 94, 95, 97]

  for n in d
    K, a = number_field(x^2 - n, "a")
    for k in 1:5
      z = rand(K, -10:10)
      for i in 0:20
        for j in 1:20
          @assert z - i == z - K(i)
          @assert z + i == z + K(i)
          @assert i + z == K(i) + z
          @assert i - z == K(i) - z
          @assert z - QQFieldElem(i, j) == z - K(QQFieldElem(i, j))
          @assert z + QQFieldElem(i, j) == z + K(QQFieldElem(i, j))
          @assert QQFieldElem(i, j) - z == K(QQFieldElem(i, j)) - z
          @assert QQFieldElem(i, j) + z == K(QQFieldElem(i, j)) + z
        end
      end
    end
  end
end

@testset "AbsSimpleNumFieldElem.mutable_adhoc_binary" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  d = 3a^2 - a + 1
  cache1 = zero(K)
  cache2 = zero(K)

  @test add!(cache1, d, 3) == add!(cache2, 3, d)
  @test add!(cache1, d, ZZRingElem(3)) == add!(cache2, ZZRingElem(3), d)
  @test add!(cache1, d, QQFieldElem(2, 3)) == add!(cache2, QQFieldElem(2, 3), d)
  @test sub!(cache1, d, 3) == -sub!(cache2, 3, d)
  @test sub!(cache1, d, ZZRingElem(3)) == -sub!(cache2, ZZRingElem(3), d)
  @test sub!(cache1, d, QQFieldElem(2, 3)) == -sub!(cache2, QQFieldElem(2, 3), d)
  @test mul!(cache1, d, 3) == mul!(cache2, 3, d)
  @test mul!(cache1, d, ZZRingElem(3)) == mul!(cache2, ZZRingElem(3), d)
  @test mul!(cache1, d, QQFieldElem(2, 3)) == mul!(cache2, QQFieldElem(2, 3), d)
end

@testset "AbsSimpleNumFieldElem.powering" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  d = a^2 + 2a - 7

  @test d^5 == -13195*a^2 + 72460*a + 336
  @test d^(-2) == ZZRingElem(2773)//703921*a^2 + ZZRingElem(1676)//703921*a + ZZRingElem(12632)//703921
  @test d^0 == 1

  z = cyclotomic_field(3)[2]
  @test z^typemin(Int) == z # order 3
end

@testset "AbsSimpleNumFieldElem.comparison" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  c = 3a^2 - a + 1
  d = a^2 + 2a - 7

  @test c != d
  @test c == 3a^2 - a + 1
end

@testset "AbsSimpleNumFieldElem.adhoc_comparison" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  c = 3a^2 - a + 1
  b = K(5)

  for T in [Int, UInt, BigInt, ZZRingElem, QQFieldElem,
            Rational{Int}, Rational{BigInt}]
    @test c != T(5)
    @test T(5) != c
    @test b == T(5)
    @test T(5) == b
  end

  @test K(QQFieldElem(2, 3)) == QQFieldElem(2, 3)
  @test 5 == K(5)
  @test ZZRingElem(5) == K(5)
  @test QQFieldElem(2, 3) == K(QQFieldElem(2, 3))
end

@testset "AbsSimpleNumFieldElem.inversion" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  c = 3a^2 - a + 1

  @test inv(c)*c == 1
end

@testset "AbsSimpleNumFieldElem.exact_division" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  c = 3a^2 - a + 1
  d = a^2 + 2a - 7

  @test divexact(c, d) == c*inv(d)
end

@testset "AbsSimpleNumFieldElem.adhoc_exact_division" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  c = 3a^2 - a + 1

  @test divexact(7c, 7) == c
  @test divexact(7c, ZZRingElem(7)) == c
  @test divexact(QQFieldElem(2, 3)*c, QQFieldElem(2, 3)) == c
end

@testset "AbsSimpleNumFieldElem.divides" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  c = 3a^2 - a + 1
  d = a^2 + 2a - 7

  flag, q = divides(c, d)

  @test flag
  @test q == divexact(c, d)
end

@testset "AbsSimpleNumFieldElem.norm_trace" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  c = 3a^2 - a + 1

  @test norm(c) == 113
  @test tr(c) == -15
end

@testset "AbsSimpleNumFieldElem.representation_matrix" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")

  for i in 1:1000
    b = sum(rand(-10:10) * a^i for i in 0:2)//rand(1:10)
    Mb = representation_matrix(b)
    Mbb, d = representation_matrix_q(b)
    for j in 1:3
      @test b * a^(j - 1) == sum(Mb[j, l] * a^(l - 1) for l in 1:3)
    end
    @test all(Mb[k, l] == Mbb[k, l]//d for k in 1:3 for l in 1:3)
  end

  K, a = number_field(x^2 + 28, "a")
  b = -1//4 * a + 1//2
  Mb = representation_matrix(b)
  @test base_ring(Mb) == QQ
  @test Mb == QQ[1//2 -1//4; 7 1//2]
  Mbb, d = representation_matrix_q(b)
  @test Mbb == ZZ[2 -1; 28 2]
  @test d == 4
  @test base_ring(Mbb) == ZZ
end

@testset "AbsSimpleNumFieldElem.minpoly" begin
  # Elements generating the field, a proper subfield and QQ, with their
  # minimal polynomials; the rings of the results; integral and non-integral
  # elements; and the minimal polynomial of the representation matrix, in
  # fields of several degrees.
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^4 - 2, "a")
  @test minpoly(a) == x^4 - 2
  @test minpoly(a^2) == x^2 - 2
  @test minpoly(a^2//3 + 1) == (x - 1)^2 - 2//9
  @test minpoly(K(3//5)) == x - 3//5
  @test minpoly(K(0)) == x
  @test minpoly(K(1)) == x - 1
  @test degree(a^3) == 4
  @test degree(a^2 + 1) == 2
  @test (@inferred minpoly(R, a^2)) == x^2 - 2
  k, z = cyclotomic_field(12; cached = false)
  @test minpoly(R, z + z^-1) == x^2 - 3

  S, y = polynomial_ring(QQ, "y"; cached = false)
  @test parent(minpoly(a)) === R
  @test parent(minpoly(a, QQ)) === R
  @test minpoly(S, a^2) == y^2 - 2 && parent(minpoly(S, a^2)) === S
  Zx, t = polynomial_ring(ZZ, "t")
  @test minpoly(Zx, a^2) == t^2 - 2 && parent(minpoly(Zx, a^2)) === Zx
  @test minpoly(a^2, ZZ) isa ZZPolyRingElem
  @test_throws ErrorException minpoly(Zx, a^2//3)

  for f in [[x^n - 2 for n in (1, 2, 3, 5, 6, 12)]; 3*x^3 + x + 1//2]
    L, b = number_field(f, "b"; cached = false)
    for c in (b, b^2, b^3 - b^2//2 + 3, b^4 - 5*b^2, ZZ(2)^100 * b^6 // 3)
      @test minpoly(c) == minpoly(R, representation_matrix(c))
    end
  end

  L, b = number_field(x^64 - 2, "b"; cached = false)
  q = (ZZ(2)^256 + 1)//3
  @test minpoly(q * b^32) == x^2 - 2 * q^2
  @test minpoly(b^32 + q) == (x - q)^2 - 2
  @test minpoly(L(q)) == x - q

  # From the primes after 100: 101 divides the discriminant of x^2 - 101,
  # 103 that of x^2 - 103; for x^2 - 10406, 10406 = 3 + 101 * 103, the lift
  # x^2 - 3 is unchanged by 103 and must be rejected.
  for c in (101, 103, 10406)
    L, b = number_field(x^4 - c, "b"; cached = false)
    @test Nemo._minpoly_multimodular(R, b^2, 100) == x^2 - c
    @test Nemo._minpoly_multimodular(R, b, 100) == x^4 - c
  end
end

@testset "AbsSimpleNumFieldElem.Polynomials" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")
  S, y = polynomial_ring(K, "y")

  f = (3a^2 - a + 1)*y^2 + (3a - 1)*y + (2a^2 - a - 2)

  @test f^20*f^30 == f^25*f^25
  @test f^20*f^30 == mul_classical(f^20, f^30)
  @test f^20*f^30 == sqr_classical(f^25)
end

@testset "AbsSimpleNumFieldElem.PrettyOrdering" begin
  R, x = polynomial_ring(QQ, "x")
  K, a = number_field(x^3 + 3x + 1, "a")
  @test Nemo.pretty_lt(a, a^2)
  @test Nemo.pretty_lt(1//2*a, a)
  @test !Nemo.pretty_lt(1//2*a + 1, a)
end

@testset "AbsSimpleNumFieldElem.Misc" begin
  k, = cyclotomic_field(5; cached = false)
  @test Nemo.is_cyclo_type(k)
  @test !Nemo.is_maxreal_type(k)

  k, = cyclotomic_real_subfield(5; cached = false)
  @test !Nemo.is_cyclo_type(k)
  @test Nemo.is_maxreal_type(k)
end

@testset "AbsSimpleNumFieldElem.Solve" begin
  R, x = polynomial_ring(QQ, :x)
  K, a = number_field(x^3 + 3x + 1, :a)
  A = matrix(K, [1 a; a^2 1])

  @test AbstractAlgebra.Solve.matrix_normal_form_type(K) === AbstractAlgebra.Solve.FFLUTrait()
  @test AbstractAlgebra.Solve.matrix_normal_form_type(typeof(K)) === AbstractAlgebra.Solve.FFLUTrait()
  @test AbstractAlgebra.Solve.matrix_normal_form_type(A) === AbstractAlgebra.Solve.FFLUTrait()
  @test AbstractAlgebra.Solve.matrix_normal_form_type(typeof(A)) === AbstractAlgebra.Solve.FFLUTrait()

  C = solve_init(A)
  @test C isa AbstractAlgebra.solve_context_type(K)
  @test C isa AbstractAlgebra.solve_context_type(typeof(K))
  @test C isa AbstractAlgebra.solve_context_type(A)
  @test C isa AbstractAlgebra.solve_context_type(typeof(A))
  @test AbstractAlgebra.Solve.matrix_normal_form_type(C) === AbstractAlgebra.Solve.LUTrait()
  @test solve(C, [K(1), a]) == solve(A, [K(1), a])
end
