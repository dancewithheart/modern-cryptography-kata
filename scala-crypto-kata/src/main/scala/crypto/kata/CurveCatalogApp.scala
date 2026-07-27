package crypto.kata

import crypto.kata.SmallCurveCatalog.Summary

object CurveCatalogApp {
  @main
  def printSmallCurveCatalog(): Unit = {
    val curves =
      SmallCurveCatalog
        .enumerate(
          maximumPrime = 97,
          minimumPrimeSubgroupOrder = 11
        )
        .sortBy(summary =>
          (
            -summary.largestPrimeSubgroupOrder,
            summary.curve.p,
            summary.curve.a,
            summary.curve.b
          )
        )
//        .filter(_.hasPointWithYZero)
//        .take(30)
    val selectedCurves = schnorrTargets(curves)
    println(SmallCurveCatalog.renderMarkdown(selectedCurves))
  }

  def schnorrTargets(summaries: Vector[Summary]): Vector[Summary] =
    summaries.filter { summary =>
      summary.wholeGroupHasPrimeOrder &&
        summary.cofactor == 1 &&
        !summary.hasPointWithYZero
    }

  def cofactorTargets(summaries: Vector[Summary]): Vector[Summary] =
    summaries.filter { summary =>
      !summary.wholeGroupHasPrimeOrder &&
        summary.cofactor > 1
    }

  def orderTwoAttackTargets(summaries: Vector[Summary]): Vector[Summary] =
    summaries.filter(_.hasPointWithYZero)
}
