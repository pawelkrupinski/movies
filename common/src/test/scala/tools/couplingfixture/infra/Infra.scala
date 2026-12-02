package tools.couplingfixture.infra

import tools.couplingfixture.infra.shared.Gate

// CouplingSpec's fixture for INFRASTRUCTURE packages (the helpers are in the `shared` package, declared infrastructure) (Coupling.Collaborators.infrastructureType): the shared concurrency
// helpers' stand-ins (Gate, Busy), a class holding one (Gated), a class holding one and a real collaborator (Booked).

/** A real collaborator: it keeps a total. */
final class Ledger {
  private var total = 0
  def add(n: Int): Int = { total += n; total }
}

final class Gated(gate: Gate) { def go(): Boolean = gate.flip() }

final class Booked(gate: Gate, ledger: Ledger) { def go(): Int = if (gate.flip()) ledger.add(1) else 0 }
