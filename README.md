# QuePaxa in OCaml

A small OCaml implementation of the concrete QuePaxa consensus protocol for
one slot. The protocol uses immutable state and the OCaml standard library.
The runnable demo uses a simulated clock and network.

## Run the demo

```sh
dune build
dune exec bin/demo.exe
dune exec bin/demo.exe -- --hedge-delay 0 --preferred-lag 20 --seed 42
```

The demo runs three proposers and three recorders. By default the preferred
proposer starts at 0 ms, and the backups are eligible at 5 ms and 10 ms.
Each recorder has a fixed one-way delay of 1, 2, or 3 ms. The slow scenario
adds 20 ms to the preferred proposer's outgoing requests. The unavailable
scenario leaves that proposer offline.

With the defaults the healthy proposer decides `alpha` in one round trip
(4 ms). In the slow and unavailable scenarios, a backup decides `bravo` at
17 ms. Try changing the delay to see when backups start and how overlapping
proposals affect the decision path.

## Read the protocol

- `Recorder.record` keeps the first and best proposal for the current step
  and the best proposal for the immediately preceding step. It returns a new
  recorder and a reply snapshot.
- `Proposer.receive` gathers a majority of distinct recorder replies. It can
  advance, decide, or catch up to a later step reported by a recorder. The
  proposer uses a reserved priority only for the preferred proposer in the
  first round. Later rounds use randomized priorities for every proposer.
- The demo schedules hedges once per slot and models immediate decision
  notification for backups that are still waiting to start. In-flight requests
  and already active proposers keep running so the demo can check agreement
  across all decisions it observes.

The experiment uses fixed membership and in-memory state. Multi-slot
replication, real transport, and adaptive hedging are outside this first pass.
The core follows Algorithms 3 and 4. [QuePaxa paper, Sections 4.2 and 5](https://bford.info/pub/os/quepaxa/quepaxa.pdf)

## Deterministic simulation tests

```sh
dune runtest
dune exec test/scenarios.exe -- --seed 42
```

The tests in `test/` drive the same single-slot protocol through a simulated
message queue. Scripted schedules cover overlapping fast and slow decisions,
duplicate and stale replies, proposer catch-up, and loss of a recorder quorum.
The seed sweep varies message timing, reply duplication, and replica
availability. Failures in the sweep report the seed and message trace. The
replay command prints the trace for one schedule.

The ledger scenario uses a test-only learner. A backup commits two slots while
the preferred replica is disconnected. On reconnect, the learner receives the
missing commits out of order and with duplicates. The test checks the exact
applied log and final balance on all three replicas.
