package crypto.kata

object Schnorr {
  final case class Parameters(generator: Point, order: BigInt) {
    require(generator != Point.Infinity, "generator must not be infinity")
    require(order > 1, s"order must be greater than 1, got $order")
  }

  final case class SecretKey(value: BigInt)
  final case class PublicKey(point: Point)

  final case class Nonce(value: BigInt)

  final case class Commitment(point: Point)

  final case class Challenge(value: BigInt)

  final case class Response(value: BigInt)

  final case class Proof(
    commitment: Commitment,
    challenge: Challenge,
    response: Response
  )

  def publicKey(params: Parameters, secretKey: SecretKey): PublicKey = {
    val x = secretKey.value.mod(params.order)
    PublicKey(
      ScalarMult.multiply(x, params.generator)
    )
  }

  def commit(params: Parameters, nonce: Nonce): Commitment = {
    val r = nonce.value.mod(params.order)
    Commitment(
      ScalarMult.multiply(r, params.generator)
    )
  }

  def respond(
     params: Parameters,
     secretKey: SecretKey,
     nonce: Nonce,
     challenge: Challenge
   ): Response = {
    val x = secretKey.value.mod(params.order)
    val r = nonce.value.mod(params.order)
    val c = challenge.value.mod(params.order)

    // z = r + c*x mod order
    Response(
      (r + c * x).mod(params.order)
    )
  }

  def prove(
     params: Parameters,
     secretKey: SecretKey,
     nonce: Nonce,
     challenge: Challenge
   ): Proof =
    Proof(
      commitment = commit(params, nonce),
      challenge = challenge,
      response = respond(params, secretKey, nonce, challenge)
    )

  def verify(
    params: Parameters,
    publicKey: PublicKey,
    proof: Proof
  ): Boolean = {
    val c = proof.challenge.value.mod(params.order)
    val z = proof.response.value.mod(params.order)

    // Verifier checks:
    //   zG = R + cX
    // where:
    //   X = xG
    //   R = rG
    //   z = r + cx
    val lhs =  ScalarMult.multiply(z, params.generator)
    val rhs = proof.commitment.point +
        ScalarMult.multiply(c, publicKey.point)

    lhs == rhs
  }

  def recoverSecretFromNonceReuse(
     params: Parameters,
     first: Proof,
     second: Proof
   ): BigInt = {
    require(
      first.commitment == second.commitment,
      "nonce reuse recovery requires same commitment R"
    )

    val c1 = first.challenge.value.mod(params.order)
    val c2 = second.challenge.value.mod(params.order)
    val z1 = first.response.value.mod(params.order)
    val z2 = second.response.value.mod(params.order)

    // z1 = r + c1*x
    // z2 = r + c2*x
    // z1 - z2 = (c1 - c2) * x    // denominator
    // x = (z1 - z2) / (c1 - c2) mod order
    val denominator =  (c1 - c2).mod(params.order)
    val denominatorInv = GroupUtil.inverseModUnsafe(denominator, params.order)
    ((z1 - z2) * denominatorInv).mod(params.order)
  }
}
