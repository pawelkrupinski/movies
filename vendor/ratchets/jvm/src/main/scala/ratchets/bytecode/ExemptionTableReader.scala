package ratchets.bytecode

import ratchets.bytecode.Coupling.{Exemption, Exemptions}
import ratchets.config.ExceptionTable

/** THE READ OF ONE EXEMPTION TABLE (what [[Coupling.Exemptions.parse]] returns; the two row shapes are described there):
  * each row refused with its line number when its columns, kind, pattern, value or why do not hold, then the contracts
  * checked against each other.
  */
private[bytecode] object ExemptionTableReader {
  import Exemptions.{AllKinds, ContractKinds, ContractSizeKind, SingleKinds}

  def read(lines: Seq[String]): Exemptions = {
    val rows = lines.zipWithIndex.flatMap { case (line, index) => row(line, index + 1) }
    checkContracts(rows)
    Exemptions(rows)
  }

  private def bad(n: Int, why: String): Nothing =
    throw new IllegalArgumentException(s"coupling-exemptions.tsv line $n: $why")

  private def isNumber(text: String): Boolean = text.nonEmpty && text.forall(_.isDigit)

  private def row(line: String, n: Int): Option[Exemption] =
    if (line.trim.isEmpty || line.startsWith("#")) None else Some(checked(line.split("\t", -1), n))

  private def checked(cols: Array[String], n: Int): Exemption = {
    val model = cols.length == 5 && ExceptionTable.isDate(cols(2))
    val exemption = shaped(cols, model, n)
    validateName(exemption, n)
    validateValue(exemption, n)
    if (exemption.why.trim.isEmpty || !model && exemption.owner.trim.isEmpty)
      bad(n, s"${exemption.pattern} has no owner or no why")
    exemption
  }

  /** The row of the columns in either shape (`model`: the one exception model's), refused when they fit neither. */
  private def shaped(cols: Array[String], model: Boolean, n: Int): Exemption = {
    if (!model && cols.length != 5 && cols.length != 6)
      bad(
        n,
        "not `kind<TAB>pattern<TAB>added<TAB>why<TAB>limit|exempt` (nor `kind<TAB>pattern<TAB>limit|exempt<TAB>owner<TAB>why[<TAB>added]`)")
    val exemption =
      if (model) Exemption(cols(0), cols(1), cols(4), owner = "", why = cols(3), added = cols(2))
      else Exemption(cols(0), cols(1), cols(2), cols(3), cols(4), if (cols.length == 6) cols(5) else "")
    if (!model && cols.length == 6 && !ExceptionTable.isDate(exemption.added))
      bad(n, s"`${exemption.added}` is no date (YYYY-MM-DD)")
    exemption
  }

  /** The kind is known and names what it should, and the pattern is there. */
  private def validateName(row: Exemption, n: Int): Unit = {
    if (SingleKinds(row.kind) && row.pattern.contains("*")) bad(n, s"a `${row.kind}` row names one ${row.kind}, no `*`")
    if (!AllKinds(row.kind)) bad(n, s"unknown kind `${row.kind}`")
    if (row.pattern.isEmpty) bad(n, "no pattern")
  }

  /** The value is `exempt` or a number where the kind is a limit, a contract's name where it is a contract's. */
  private def validateValue(row: Exemption, n: Int): Unit = {
    if (!ContractKinds(row.kind) && row.value != "exempt" && !isNumber(row.value))
      bad(n, s"`${row.value}` is neither `exempt` nor a limit")
    if (ContractKinds(row.kind) && row.value.trim.isEmpty) bad(n, "a contract row names its contract")
    if (row.kind == ContractSizeKind && !isNumber(row.value)) bad(n, "a `contract-size` row is a number")
  }

  /** Every contract has users and members, and a `contract-size` row names a declared contract. */
  private def checkContracts(rows: Seq[Exemption]): Unit = {
    val users = rows.filter(_.kind == "contract").map(_.value).toSet
    val members = rows.filter(_.kind == "member").map(_.value).toSet
    (users ++ members).foreach { c =>
      if (!users(c))
        throw new IllegalArgumentException(
          s"coupling-exemptions.tsv: contract $c has members but no `contract` row naming its users")
      if (!members(c))
        throw new IllegalArgumentException(s"coupling-exemptions.tsv: contract $c has users but no `member` rows")
    }
    rows.filter(_.kind == ContractSizeKind).map(_.pattern).filterNot(users).foreach { c =>
      throw new IllegalArgumentException(
        s"coupling-exemptions.tsv: a `contract-size` row for $c, which is no declared contract")
    }
  }
}
