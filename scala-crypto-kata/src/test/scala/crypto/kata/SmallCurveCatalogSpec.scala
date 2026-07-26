package crypto.kata

import zio.test.*

object SmallCurveCatalogSpec extends ZIOSpecDefault {
  import SmallCurveCatalog.*
  import SmallCurveCatalog.Point.*

  override def spec: Spec[TestEnvironment, Any] =
    suite("Small elliptic-curve catalogue")(
      test("F17 curve y² = x³ + 3x + 5 has prime group order 23") {
        val summary = KnownTargets.SchnorrPrimeOrder23

        assertTrue(
          summary.groupOrder == 23,
          summary.wholeGroupHasPrimeOrder,
          summary.largestPrimeSubgroupOrder == 23,
          summary.cofactor == 1,
          summary.curve.isOnCurve(Affine(1, 3)),
          summary.curve.orderOf(Affine(1, 3)) == 23
        )
      },

      test("F17 curve y² = x³ + 2x + 3 has subgroup order 11 and cofactor 2") {
        val summary = KnownTargets.PrimeSubgroup11

        assertTrue(
          summary.groupOrder == 22,
          summary.largestPrimeSubgroupOrder == 11,
          summary.cofactor == 2,
          summary.curve.isOnCurve(Affine(3, 6)),
          summary.curve.orderOf(Affine(3, 6)) == 11
        )
      },

      test("current F97 curve exposes composite-order behavior") {
        val summary = KnownTargets.CompositeOrderLab

        val generator = Affine(0, 10)

        assertTrue(
          summary.groupOrder == 100,
          summary.curve.orderOf(generator) == 50,
          summary.hasPointWithYZero,
          summary.curve.multiply(50, generator) == Infinity
        )
      },

      test("catalogue search finds prime-order and cofactor targets") {
        val summaries =
          enumerate(
            maximumPrime = 23,
            minimumPrimeSubgroupOrder = 11
          )

        assertTrue(
          summaries.exists(_.wholeGroupHasPrimeOrder),
          summaries.exists(_.cofactor > 1),
          summaries.forall(_.largestPrimeSubgroupOrder.isProbablePrime(80))
        )
      }
    )
}