#!/usr/bin/env python3
"""Independent installed-jar acceptance for Prism's local graph transactions."""
from collections import Counter
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import zipfile

ROOT = Path(__file__).resolve().parents[1]
jars = sorted((ROOT / "target").glob("scala-*/prism_3-*.jar"))
jars = [p for p in jars if not p.name.endswith(("-sources.jar", "-javadoc.jar"))]
assert len(jars) == 1, jars
jar = jars[0].resolve()
with zipfile.ZipFile(jar) as z:
    assert "prism/graph/GraphDeltaMain.class" in z.namelist()
log = Path(sys.argv[1]).read_text()
dependencies = re.findall(r"Attributed\(([^)]+\.jar)\)", log)
dependencies = list(dict.fromkeys(dependencies))
assert dependencies and all(Path(p).is_file() for p in dependencies), dependencies
classpath = os.pathsep.join([str(jar), *dependencies])
with tempfile.TemporaryDirectory(prefix="prism-graph-cli-") as tmp:
    cwd = Path(tmp)

    def call(text):
        file = cwd / "graph.txt"
        file.write_text(text, encoding="utf-8")
        return subprocess.run(["java", "-cp", classpath, "prism.graph.GraphDeltaMain", str(file)],
                              cwd=cwd, text=True, capture_output=True, timeout=30)

    def model(blocks):
        vertices, edges = {}, {}
        rows = []
        def projection():
            return Counter((a, b, l) for a, b, l in edges.values())
        for step, commands in enumerate(blocks, 1):
            previous = projection()
            # Literal canonical maps, deliberately independent of the Scala indexes.
            for command in commands:
                if command[0] == "DE":
                    del edges[command[1]]
            for command in commands:
                if command[0] == "DV":
                    vid = command[1]
                    del vertices[vid]
                    edges = {k: e for k, e in edges.items() if vid not in e[:2]}
            for command in commands:
                if command[0] == "V":
                    _, vid, label = command
                    vertices[vid] = label
            for command in commands:
                if command[0] == "E":
                    _, eid, a, b, label = command
                    assert a in vertices and b in vertices
                    edges[eid] = (a, b, label)
            current = projection()
            diff = {k: current[k]-previous[k] for k in current.keys() | previous.keys()}
            rows.append({
                "step": step,
                "vertices": [[k,v] for k,v in sorted(vertices.items())],
                "edges": [[k,*e] for k,e in sorted(edges.items())],
                "relations": [[*k,v] for k,v in sorted(current.items())],
                "delta": [[*k,v] for k,v in sorted(diff.items()) if v],
            })
        return rows

    def script(blocks):
        return "".join("".join(" ".join(map(str, line))+"\n" for line in block)+"COMMIT\n" for block in blocks)

    tested = 0
    for seed in range(12):
        a, b, c = -9-seed, seed, (1 << 33)+seed
        e, f, g, h, i = (100+seed*9+j for j in range(5))
        blocks = [
            [("V",a,"A"),("V",b,"B"),("V",c,"C"),("E",e,a,b,"L"),("E",f,a,b,"L"),
             ("E",g,b,b,"S"),("E",h,c,a,"X")],
            [("DE",e),("V",a,"Fresh")],
            [("E",f,b,c,"L"),("E",i,a,c,"L")],
            [("DV",b)],
            [("V",b,"Again"),("E",g,c,b,"S")],
            [("DE",g),("DV",a)],
            [("DV",b),("DV",c)],
            [("V",a,"Return"),("V",b,"Return"),("E",e,a,b,"L")],
        ]
        literal = model(blocks)
        actual = call(script(blocks))
        assert actual.returncode == 0, actual.stderr
        rows = [json.loads(line) for line in actual.stdout.splitlines()]
        assert rows == literal, (seed, rows, literal)
        tested += len(rows)
    assert tested == 96

    prefix = "V 1 A\nV 2 B\nE 9 1 2 L\nCOMMIT\n"
    invalid = [
        "V 1 A\n",
        "COMMIT\n",
        "DV 99\nCOMMIT\n",
        "DE 99\nCOMMIT\n",
        "V 1 A\nE 1 1 2 L\nCOMMIT\n",
        "V 1 A\nE 1 1 1 L\nE 1 1 1 L\nCOMMIT\n",
        prefix+"DV 1\nV 1 Again\nCOMMIT\n",
        prefix+"DE 9\nDE 9\nCOMMIT\n",
        "V 1 a-b\nCOMMIT\n",
        "V 9223372036854775808 A\nCOMMIT\n",
        prefix+"V 3 C\n",
    ]
    for text in invalid:
        actual = call(text)
        assert actual.returncode == 2 and not actual.stdout.strip(), (text, actual)
        assert "graph replay rejected:" in actual.stderr, actual.stderr
    print(f"Verified {tested} installed-jar graph transactions and {len(invalid)} rejected files.")
