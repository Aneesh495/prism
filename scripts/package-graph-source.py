#!/usr/bin/env python3
"""Deterministic bounded source kit for Prism's native local graph replay."""
import hashlib
import io
from pathlib import Path
import sys
import tarfile

ROOT = Path(__file__).resolve().parents[1]
FILES = (
    "build.sbt",
    "docs/PROPERTY_GRAPH_MUTATION.md",
    "project/build.properties",
    "scripts/package-graph-source.py",
    "scripts/verify-graph-cli.py",
    "src/main/scala/prism/core/data/Batch.scala",
    "src/main/scala/prism/core/data/Datum.scala",
    "src/main/scala/prism/core/data/Delta.scala",
    "src/main/scala/prism/core/data/DiffTrace.scala",
    "src/main/scala/prism/core/data/Tuple.scala",
    "src/main/scala/prism/core/lattice/Coordinate.scala",
    "src/main/scala/prism/core/lattice/Frontier.scala",
    "src/main/scala/prism/core/memory/ColumnVector.scala",
    "src/main/scala/prism/core/memory/VectorizedBatch.scala",
    "src/main/scala/prism/core/semiring/BuiltinSemirings.scala",
    "src/main/scala/prism/core/semiring/ProvenanceSemiring.scala",
    "src/main/scala/prism/core/semiring/Semiring.scala",
    "src/main/scala/prism/datalog/analysis/MagicSets.scala",
    "src/main/scala/prism/datalog/analysis/Safety.scala",
    "src/main/scala/prism/datalog/analysis/Stratifier.scala",
    "src/main/scala/prism/datalog/ast/AST.scala",
    "src/main/scala/prism/datalog/compiler/Compiler.scala",
    "src/main/scala/prism/datalog/parser/Lexer.scala",
    "src/main/scala/prism/datalog/parser/Parser.scala",
    "src/main/scala/prism/engine/AggregateOp.scala",
    "src/main/scala/prism/engine/AntijoinOp.scala",
    "src/main/scala/prism/engine/DataflowGraph.scala",
    "src/main/scala/prism/engine/IterateOp.scala",
    "src/main/scala/prism/engine/JoinOp.scala",
    "src/main/scala/prism/engine/Operator.scala",
    "src/main/scala/prism/engine/Reactor.scala",
    "src/main/scala/prism/engine/UnaryOps.scala",
    "src/main/scala/prism/graph/CommunityDetection.scala",
    "src/main/scala/prism/graph/GraphDeltaMain.scala",
    "src/main/scala/prism/graph/GraphPattern.scala",
    "src/main/scala/prism/graph/PathFinder.scala",
    "src/main/scala/prism/graph/PropertyGraph.scala",
    "src/test/scala/prism/core/data/DataSuite.scala",
    "src/test/scala/prism/core/lattice/LatticeSuite.scala",
    "src/test/scala/prism/core/memory/MemorySuite.scala",
    "src/test/scala/prism/core/semiring/SemiringSuite.scala",
    "src/test/scala/prism/datalog/DatalogSuite.scala",
    "src/test/scala/prism/engine/EngineSuite.scala",
    "src/test/scala/prism/graph/GraphSuite.scala",
)

entries = {name: (ROOT / name).read_bytes() for name in FILES}
entries["MANIFEST.sha256"] = "".join(
    f"{hashlib.sha256(data).hexdigest()}  {name}\n"
    for name, data in sorted(entries.items())
).encode("ascii")
output = Path(sys.argv[1])
with tarfile.open(output, "w", format=tarfile.USTAR_FORMAT) as archive:
    for name, data in sorted(entries.items()):
        info = tarfile.TarInfo(name)
        info.size = len(data)
        info.mode = 0o644
        info.mtime = info.uid = info.gid = 0
        archive.addfile(info, io.BytesIO(data))
print(hashlib.sha256(output.read_bytes()).hexdigest(), output.stat().st_size)
