package crypto.kata

import zio.test.*

object SchnorrSpec extends ZIOSpecDefault {
  private val generator: Point =
    GroupUtil.findPointWithOrderAtLeast(20)

  private val order: BigInt =
    GroupUtil.orderOf(generator)

  private val params: Schnorr.Parameters =
    Schnorr.Parameters(generator = generator, order = order)

  private val genScalar: Gen[Any, BigInt] =
    Gen.bigInt(BigInt(0), order - 1)

  private val genNonZeroScalar: Gen[Any, BigInt] =
    Gen.bigInt(BigInt(1), order - 1)

  private val genInvertibleChallengeDelta: Gen[Any, BigInt] =
    Gen.bigInt(BigInt(1), order - 1).filter(_.gcd(order) == 1)

  private val genFullOrderSecret: Gen[Any, BigInt] =
    Gen.bigInt(BigInt(1), order - 1)
      .filter(_.gcd(order) == 1)

  override def spec: Spec[TestEnvironment, Any] =
    suite("Schnorr Sigma protocol over toy curve")(
      test("public key is X = xG") {
        check(genScalar) { x =>
          val secretKey = Schnorr.SecretKey(x)
          val publicKey = Schnorr.publicKey(params, secretKey)
          assertTrue(
            publicKey.point ==
              ScalarMult.multiply(x.mod(order), generator)
          )
        }
      },

      test("commitment is R = rG") {
        check(genScalar) { r =>
          val nonce = Schnorr.Nonce(r)
          val commitment = Schnorr.commit(params, nonce)
          assertTrue(
            commitment.point ==
              ScalarMult.multiply(r.mod(order), generator)
          )
        }
      },

      test("honest proof verifies") {
        check(genScalar, genScalar, genScalar) { (x, r, c) =>
          val secretKey = Schnorr.SecretKey(x)
          val publicKey = Schnorr.publicKey(params, secretKey)
          val proof = Schnorr.prove(
              params = params,
              secretKey = secretKey,
              nonce = Schnorr.Nonce(r),
              challenge = Schnorr.Challenge(c)
            )

          assertTrue(
            Schnorr.verify(params, publicKey, proof)
          )
        }
      },

      test("wrong response fails") {
        check(genScalar, genScalar, genScalar, genNonZeroScalar) { (x, r, c, delta) =>
          val secretKey = Schnorr.SecretKey(x)
          val publicKey = Schnorr.publicKey(params, secretKey)
          val proof = Schnorr.prove(
              params = params,
              secretKey = secretKey,
              nonce = Schnorr.Nonce(r),
              challenge = Schnorr.Challenge(c)
            )

          val tampered = proof.copy(
              response = Schnorr.Response(
                (proof.response.value + delta).mod(order)
              )
            )

          assertTrue(
            !Schnorr.verify(params, publicKey, tampered)
          )
        }
      },

      test("wrong challenge fails for full-order public keys") {
        check(genFullOrderSecret, genScalar, genScalar, genNonZeroScalar) { (x, r, c, delta) =>
          val secretKey = Schnorr.SecretKey(x)
          val publicKey = Schnorr.publicKey(params, secretKey)
          val proof = Schnorr.prove(
              params = params,
              secretKey = secretKey,
              nonce = Schnorr.Nonce(r),
              challenge = Schnorr.Challenge(c)
            )

          val tampered = proof.copy(
              challenge = Schnorr.Challenge(
                (proof.challenge.value + delta).mod(order)
              )
            )

          assertTrue(
            GroupUtil.orderOf(publicKey.point) == order,
            !Schnorr.verify(params, publicKey, tampered)
          )
        }
      },

      test("challenge tampering can be invisible for a low-order public key") {
        val witness =
          (for {
            x     <- BigInt(1) until order
            delta <- BigInt(1) until order
            if (x * delta).mod(order) == 0
          } yield (x, delta)).headOption

        witness match {
          // A prime order admits no such non-zero witness.
          case None => assertTrue(order.isProbablePrime(80))
          case Some((x, delta)) =>
            val secretKey = Schnorr.SecretKey(x)
            val publicKey = Schnorr.publicKey(params, secretKey)
            val proof = Schnorr.prove(
                params = params,
                secretKey = secretKey,
                nonce = Schnorr.Nonce(1),
                challenge = Schnorr.Challenge(1)
              )

            val tampered = proof.copy(
                challenge = Schnorr.Challenge(
                  (proof.challenge.value + delta).mod(order)
                )
              )

            assertTrue(
              GroupUtil.orderOf(publicKey.point) < order,
              ScalarMult.multiply(delta, publicKey.point) == Point.Infinity,
              Schnorr.verify(params, publicKey, tampered)
            )
        }
      },

      test("nonce reuse leaks the secret key when challenges differ invertibly") {
        check(genScalar, genScalar, genScalar, genInvertibleChallengeDelta) {
          (x, r, c1, delta) =>
            val c2 = (c1 + delta).mod(order)
            val secretKey = Schnorr.SecretKey(x)
            val first = Schnorr.prove(
                params = params,
                secretKey = secretKey,
                nonce = Schnorr.Nonce(r),
                challenge = Schnorr.Challenge(c1)
              )
            val second = Schnorr.prove(
                params = params,
                secretKey = secretKey,
                nonce = Schnorr.Nonce(r),
                challenge = Schnorr.Challenge(c2)
              )
            val recovered = Schnorr.recoverSecretFromNonceReuse(params, first, second)

            assertTrue(
              first.commitment == second.commitment,
              recovered == x.mod(order)
            )
        }
      }
    )
}
