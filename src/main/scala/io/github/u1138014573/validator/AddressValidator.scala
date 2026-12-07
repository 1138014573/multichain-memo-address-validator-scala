package io.github.u1138014573.validator

import java.util.regex.Pattern

final case class ValidationResult(
  valid: Boolean,
  family: String,
  memoSensitive: Boolean,
  error: Option[String] = None
)

object AddressValidator:
  private final case class ChainSpec(family: String, pattern: Pattern, memoSensitive: Boolean)

  private val ZeroEvm = Pattern.compile("^0x0{40}$")

  private val Specs: Map[String, ChainSpec] = Map(
    "btc" -> ChainSpec("btc", Pattern.compile("^(bc1[a-z0-9]{25,87}|[13][a-km-zA-HJ-NP-Z1-9]{25,34})$"), false),
    "bitcoin" -> ChainSpec("btc", Pattern.compile("^(bc1[a-z0-9]{25,87}|[13][a-km-zA-HJ-NP-Z1-9]{25,34})$"), false),
    "eth" -> ChainSpec("evm", Pattern.compile("^0x[0-9a-fA-F]{40}$"), false),
    "ethereum" -> ChainSpec("evm", Pattern.compile("^0x[0-9a-fA-F]{40}$"), false),
    "evm" -> ChainSpec("evm", Pattern.compile("^0x[0-9a-fA-F]{40}$"), false),
    "sol" -> ChainSpec("sol", Pattern.compile("^[1-9A-HJ-NP-Za-km-z]{32,44}$"), false),
    "solana" -> ChainSpec("sol", Pattern.compile("^[1-9A-HJ-NP-Za-km-z]{32,44}$"), false),
    "tron" -> ChainSpec("tron", Pattern.compile("^T[1-9A-HJ-NP-Za-km-z]{33}$"), false),
    "trx" -> ChainSpec("tron", Pattern.compile("^T[1-9A-HJ-NP-Za-km-z]{33}$"), false),
    "ton" -> ChainSpec("ton", Pattern.compile("^(EQ|UQ)[A-Za-z0-9_-]{46}$"), true),
    "xrp" -> ChainSpec("xrp", Pattern.compile("^r[1-9A-HJ-NP-Za-km-z]{24,34}$"), true),
    "cosmos" -> ChainSpec("cosmos", Pattern.compile("^cosmos1[a-z0-9]{38}$"), true),
    "atom" -> ChainSpec("cosmos", Pattern.compile("^cosmos1[a-z0-9]{38}$"), true),
    "xlm" -> ChainSpec("stellar", Pattern.compile("^G[A-Z2-7]{55}$"), true),
    "stellar" -> ChainSpec("stellar", Pattern.compile("^G[A-Z2-7]{55}$"), true)
  )

  def inspectAddress(chain: String, address: String, memo: String = ""): ValidationResult =
    val key = Option(chain).map(_.trim.toLowerCase).getOrElse("")
    Specs.get(key) match
      case None =>
        ValidationResult(valid = false, family = "", memoSensitive = false, error = Some("unsupported network"))
      case Some(spec) =>
        val raw = Option(address).getOrElse("")
        val trimmed = raw.trim
        if trimmed.isEmpty || trimmed != raw then
          ValidationResult(valid = false, family = spec.family, memoSensitive = spec.memoSensitive, error = Some("empty or whitespace"))
        else if spec.family == "evm" && ZeroEvm.matcher(trimmed).matches() then
          ValidationResult(valid = false, family = spec.family, memoSensitive = spec.memoSensitive, error = Some("evm zero address"))
        else if !spec.pattern.matcher(trimmed).matches() then
          ValidationResult(valid = false, family = spec.family, memoSensitive = spec.memoSensitive, error = Some("invalid format"))
        else
          val _ = memo
          ValidationResult(valid = true, family = spec.family, memoSensitive = spec.memoSensitive)

  def isValidAddress(chain: String, address: String): Boolean =
    inspectAddress(chain, address).valid
