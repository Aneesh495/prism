# Local property graph mutation and snapshots

The Scala property graph stores one canonical vertex or edge per numeric identity.
`addVertex` and `addEdge` replace an existing identity rather than creating a second
indexed record. Edge replacement may change endpoints; adjacency and label indexes
reflect the current record. The adjacency methods return detached immutable vectors.

`removeEdge(id)` returns the removed edge, if any. `removeVertex(id)` removes the
vertex and all incident edges, including self-loops and parallel edges, in one
synchronized operation. A repeated removal returns None. Unrelated edges survive.

For several related edits, use a detached canonical snapshot and a GraphDelta:

```scala
import prism.graph.*

val g = new PropertyGraph()
g.addVertex(1L, Set("A"))
g.addVertex(2L, Set("B"))
g.addEdge(7L, 1L, 2L, "LINK")
val original = g.snapshot()
val updated = g.applyDelta(GraphDelta(
  upsertVertices = Vector(Vertex(3L, Set("C"), Map.empty)),
  upsertEdges = Vector(Edge(7L, 2L, 3L, "LINK", Map.empty))
))
val restored = PropertyGraph.fromSnapshot(updated)
assert(restored.snapshot() == updated)
g.applyDelta(GraphSnapshot.between(updated, original))
assert(g.snapshot() == original)
```

Snapshot construction checks duplicate IDs and dangling edge endpoints. An atomic
delta rejects unknown removals, duplicate upserts, conflicting removals/upserts,
or any invalid resulting endpoint before changing the live graph. Canonical
snapshots sort vertices and edges by numeric identity. Individual read methods
are synchronized; use a snapshot to compare the entire graph at one instant.

This is an in-memory local data model, not persistent storage or a distributed
transaction system. It does not serialize a wire format or promise a durable
commit. No global ordering of adjacency insertion across distinct snapshot loads
is promised.

## Differential relation projection

`GraphSnapshot.relationDelta(before, after)` emits signed counts of the existing `(from, to, label)` relation. Distinct edge IDs may share a tuple; deleting one parallel edge must subtract one, not erase the fact while another remains. Results are sorted tuples, excluding zero differences. Apply positive and negative counts to an existing local differential Datalog relation using its insert/retract APIs. This is not a transaction across both engines; callers must control evaluation boundaries.

## Offline transaction replay CLI

Use the ordinary native Scala build to replay a bounded synthetic transaction file:

```text
V 1 A
V 2 B
E 7 1 2 LINK
E 8 1 2 LINK
COMMIT
DE 7
COMMIT
```

Save it as a local text file, then run `sbt "runMain prism.graph.GraphDeltaMain /path/to/graph.txt"`.
Each COMMIT applies one validated graph delta and emits a deterministic JSON
snapshot, signed relation changes and multiset counts. V and E upsert an ID;
DV and DE remove IDs. Labels use ASCII letters, digits or underscore, up to
24 characters. Input is limited to 64 KiB, 512 commands and 128 transactions.
A rejected input exits nonzero without printing a partial success stream.
The CLI compares the actual native Datalog projection to the graph relation
after each transaction. It is a local in-memory replay, not a database or
distributed commit protocol.

## Detached native source kit

`python3 scripts/package-graph-source.py /tmp/prism-graph.tar` produces a
deterministic scoped source archive with exact SHA-256 checksums for the local
graph, Datalog, core algebra and direct engine source, relevant tests and CLI
acceptance. It excludes the main Prism CLI, storage, network, examples and other
unrelated subsystems. Extract, verify checksums and run the same Scala build
with the pinned Scala/sbt versions and runtime dependencies available:

```sh
sha256sum -c MANIFEST.sha256
sbt -Dsbt.log.noformat=true -batch test package "show Runtime / dependencyClasspath" | tee /tmp/classpath.txt
python3 scripts/verify-graph-cli.py /tmp/classpath.txt
```

The installed-jar harness launches independent Java processes from a fresh
temporary directory; it compares literal generated transactions and rejection
cases, rather than relying only on library unit tests. Toolchain dependencies
may need preinstallation; no application network or external data is used.
