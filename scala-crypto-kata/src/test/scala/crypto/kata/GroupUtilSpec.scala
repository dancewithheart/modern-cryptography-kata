package crypto.kata

import zio.test.*

object GroupUtilSpec extends ZIOSpecDefault {
  private val genAffinePoint: Gen[Any, Point] =
    Gen.fromIterable {
      Curve.points.collect {
        case p @ Point.Affine(_, _) => p
      }
    }

  override def spec: Spec[TestEnvironment, Any] =
    suite("Group utilities for toy elliptic curve")(
      test("orderOf returns n such that nP = O") {
        check(genAffinePoint) { p =>
          val order =  GroupUtil.orderOf(p)
          assertTrue(
            order > 0,
            ScalarMult.multiply(order, p) == Point.Infinity
          )
        }
      },

      test("orderOf returns the first positive n such that nP = O") {
        check(genAffinePoint) { p =>
          val order = GroupUtil.orderOf(p)

          val smallerMultiples =
            (BigInt(1) until order).map { n =>
              ScalarMult.multiply(n, p)
            }

          assertTrue(
            smallerMultiples.forall(_ != Point.Infinity)
          )
        }
      },

      test("findPointWithOrderAtLeast returns a point with sufficient order") {
        val minOrder =  BigInt(20)
        val p = GroupUtil.findPointWithOrderAtLeast(minOrder)

        assertTrue(
          p != Point.Infinity,
          GroupUtil.orderOf(p) >= minOrder
        )
      },

      test("scalarMod normalizes into [0, order)") {
        check(Gen.bigInt(BigInt(-1000), BigInt(1000)), Gen.bigInt(BigInt(2), BigInt(100))) {
          (k, order) =>
            val normalized = GroupUtil.scalarMod(k, order)

            assertTrue(
              normalized >= 0,
              normalized < order,
              normalized == k.mod(order)
            )
        }
      },

      test("inverseModUnsafe computes modular inverse for coprime inputs") {
        check(Gen.bigInt(BigInt(2), BigInt(100))) { modulus =>
          val maybeA = (BigInt(1) until modulus).find(_.gcd(modulus) == 1)
          maybeA match {
            case None =>  assertTrue(true)
            case Some(a) =>
              val inv = GroupUtil.inverseModUnsafe(a, modulus)
              assertTrue(
                (a * inv).mod(modulus) == 1
              )
          }
        }
      },

      test("inverseModUnsafe rejects non-coprime inputs") {
        assertTrue(
          scala.util.Try(GroupUtil.inverseModUnsafe(6, 9)).isFailure
        )
      },

      test("findInvertibleScalarMod returns scalar coprime to modulus") {
        check(Gen.bigInt(BigInt(3), BigInt(100))) { modulus =>
          val scalar = GroupUtil.findInvertibleScalarMod(modulus)

          assertTrue(
            scalar >= 2,
            scalar < modulus,
            scalar.gcd(modulus) == 1
          )
        }
      }
    )
}
