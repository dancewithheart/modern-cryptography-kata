package crypto.kata

object SmallCurveCatalog {
  enum Point {
    case Infinity
    case Affine(x: BigInt, y: BigInt)
  }

  final case class Curve(p: BigInt, a: BigInt, b: BigInt) {
    require(p > 3, s"field characteristic must be greater than 3, got $p")
    require(p.isProbablePrime(80), s"modulus must be prime, got $p")
    require(discriminantTerm != 0, s"singular curve: p=$p, a=$a, b=$b"
    )

    private def mod(n: BigInt): BigInt = n.mod(p)

    // For y² = x³ + ax + b, nonsingularity requires:
    //
    //   4a³ + 27b² != 0 mod p
    val discriminantTerm: BigInt = mod(4 * a.modPow(3, p) + 27 * b.modPow(2, p))

    def isOnCurve(point: Point): Boolean =
      point match {
        case Point.Infinity => true
        case Point.Affine(x, y) => mod(y * y) == mod(x * x * x + a * x + b)
      }

    def negate(point: Point): Point =
      point match {
        case Point.Infinity => Point.Infinity
        case Point.Affine(x, y) => Point.Affine(x, mod(-y))
      }

    def add(left: Point, right: Point): Point = {
      require(isOnCurve(left), s"left point is not on curve: $left")
      require(isOnCurve(right), s"right point is not on curve: $right")
      (left, right) match {
        case (Point.Infinity, _) => right
        case (_, Point.Infinity) => left
        case (Point.Affine(x1, y1), Point.Affine(x2, y2))
          if x1 == x2 && mod(y1 + y2) == 0 => Point.Infinity
        case (Point.Affine(x1, y1), Point.Affine(x2, y2)) =>
          val slope =
            if (left == right) {
              val numerator = mod(3 * x1 * x1 + a)
              val denominator = mod(2 * y1)
              mod(numerator * Field.modInverse(denominator, p))
            } else {
              val numerator = mod(y2 - y1)
              val denominator = mod(x2 - x1)
              mod(numerator * Field.modInverse(denominator, p))
            }

          val x3 = mod(slope * slope - x1 - x2)
          val y3 = mod(slope * (x1 - x3) - y1)
          Point.Affine(x3, y3)
      }
    }

    def multiply(scalar: BigInt, point: Point): Point = {
      require(scalar >= 0, s"scalar must be non-negative, got $scalar")
      require(isOnCurve(point), s"point is not on curve: $point")
      var n = scalar
      var accumulator = Point.Infinity
      var base = point
      while (n > 0) {
        if ((n & 1) == 1) {
          accumulator = add(accumulator, base)
        }
        base = add(base, base)
        n = n >> 1
      }
      accumulator
    }

    lazy val points: Vector[Point] = {
      require(p <= 1000, s"refusing exhaustive enumeration over F_$p")

      val affine =
        for {
          x <- (BigInt(0) until p).toVector
          y <- (BigInt(0) until p).toVector
          point = Point.Affine(x, y)
          if isOnCurve(point)
        } yield point

      Point.Infinity +: affine
    }

    lazy val groupOrder: BigInt = BigInt(points.size)

    def orderOf(point: Point): BigInt = {
      require(point != Point.Infinity, "orderOf requires an affine point")
      require(isOnCurve(point), s"point is not on curve: $point")
      var multiple = Point.Infinity
      var n = BigInt(0)
      while (n <= groupOrder) {
        multiple = add(multiple, point)
        n = n + 1
        if (multiple == Point.Infinity) {
          return n
        }
      }

      throw new IllegalStateException(
        s"failed to find point order within group size $groupOrder"
      )
    }
  }

  final case class Summary(
    curve: Curve,
    groupOrder: BigInt,
    largestPrimeSubgroupOrder: BigInt,
    generator: Point,
    cofactor: BigInt,
    wholeGroupHasPrimeOrder: Boolean,
    hasPointWithYZero: Boolean,
    orderHistogram: Map[BigInt, Int]
  )

  def summarize(curve: Curve): Summary = {
    val affinePoints = curve.points.collect {
        case point @ Point.Affine(_, _) => point
      }

    val pointOrders = affinePoints.map { point =>
        point -> curve.orderOf(point)
      }

    val primeOrderTargets = pointOrders.filter { case (_, order) =>
        order.isProbablePrime(80)
      }

    val (generator, primeOrder) = primeOrderTargets.maxByOption(_._2).getOrElse {
        throw new IllegalStateException(
          s"no prime-order point found for $curve"
        )
      }

    val histogram = pointOrders.groupMapReduce(_._2)(_ => 1)(_ + _)

    Summary(
      curve = curve,
      groupOrder = curve.groupOrder,
      largestPrimeSubgroupOrder = primeOrder,
      generator = generator,
      cofactor = curve.groupOrder / primeOrder,
      wholeGroupHasPrimeOrder = curve.groupOrder.isProbablePrime(80),
      hasPointWithYZero = affinePoints.exists {
        case Point.Affine(_, y) => y == 0
//        case Point.Infinity     => false
      },
      orderHistogram = histogram
    )
  }

  def enumerate(
                 maximumPrime: Int,
                 minimumPrimeSubgroupOrder: BigInt
               ): Vector[Summary] = {
    val primes =
      (5 to maximumPrime).toVector
        .map(BigInt(_))
        .filter(_.isProbablePrime(80))

    val results = for {
        p <- primes
        a <- BigInt(0) until p
        b <- BigInt(0) until p
        discriminant =
          (4 * a.modPow(3, p) + 27 * b.modPow(2, p)).mod(p)
        if discriminant != 0
        summary = summarize(Curve(p, a, b))
        if summary.largestPrimeSubgroupOrder >= minimumPrimeSubgroupOrder
      } yield summary

    results.toVector
  }

  def renderMarkdown(summaries: Iterable[Summary]): String = {
    val header = "| p | a | b | #E(Fp) | largest prime q | cofactor | generator | prime group | y=0 point |"
    val separator = "|---:|---:|---:|---:|---:|---:|---|:---:|:---:|"

    val rows =
      summaries.map { summary =>
        val generator =
          summary.generator match {
            case Point.Infinity => "O"
            case Point.Affine(x, y) => s"($x,$y)"
          }

        s"| ${summary.curve.p} | ${summary.curve.a} | ${summary.curve.b} | " +
          s"${summary.groupOrder} | ${summary.largestPrimeSubgroupOrder} | " +
          s"${summary.cofactor} | $generator | " +
          s"${summary.wholeGroupHasPrimeOrder} | ${summary.hasPointWithYZero} |"
      }

    (header +: separator +: rows.toVector).mkString("\n")
  }

  object KnownTargets {
    // Entire curve group has prime order 23.
    //
    // Good for Schnorr and Fiat–Shamir:
    // every non-infinity point generates the full group.
    val SchnorrPrimeOrder23: Summary = summarize(Curve(p = 17, a = 3, b = 5))

    // Group order 22, with a prime-order subgroup of order 11.
    //
    // Good for illustrating subgroup selection and cofactor 2.
    val PrimeSubgroup11: Summary = summarize(Curve(p = 17, a = 2, b = 3))

    // Your current curve has group order 100.
    // (0,10) has order 50 and the curve has points with y = 0.
    //
    // Good for low-order, composite-order, vertical-tangent,
    // and protocol-assumption regression tests.
    val CompositeOrderLab: Summary = summarize(Curve(p = 97, a = 2, b = 3))
  }
}
