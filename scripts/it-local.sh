#!/usr/bin/env bash
# Purpose: Run the it/ layer locally against a MongoDB of this run's own
#
# Run the it/ layer locally against a MongoDB of this run's own.
#
#   scripts/it-local.sh                      # sbt itAll
#   scripts/it-local.sh 'worker/IntegrationTest/testOnly integration.FooSpec'
#
# Why a server of its own, not the shared mongod on :28017: scripts/own_mongod.py (2026-10-12's seven suites failed
# behind another agent's writes). It is a single-node replica set on a free port, its data in a temporary directory,
# removed when the run ends — however it ends. MONGODB_DB is set too (`kinowo_it`): no other run can reach this server,
# so the prefix cannot collide.
set -euo pipefail

cd "$(dirname "$0")/.."

# ONE BUILDER PER target/ (scripts/sbt-warm, --exclusive): this sbt and the checkout's kept server would compile the same
# classes at once, so it waits for the server's running command and holds the server's next ones until it ends. Not IN
# the server: the it/ suites run in the sbt JVM and read MONGODB_URI from its environment, which a kept server lacks.
# scripts/own_mongod.py run starts the server, runs this with OWN_MONGOD_URI set and ends the server after it, however it
# ends (a TERM, INT or HUP included); its status is sbt's, or 1 when the server never became PRIMARY.
exec python3 -B scripts/own_mongod.py run it -- sh -c \
  'MONGODB_URI="$OWN_MONGOD_URI" MONGODB_DB=kinowo_it exec scripts/sbt-warm --exclusive scripts/it-local.sh sbt "$@"' _ "${@:-itAll}"
