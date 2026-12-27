#!/usr/bin/env python3
"""Deterministic offline source package for the standalone Scala grid study."""
import argparse
import hashlib
import io
from pathlib import Path
import tarfile

ROOT = Path(__file__).resolve().parents[1]
FILES = (
    "build.sbt", "project/build.properties", "docs/finite-grid-interpolation.md",
    "examples/finite-grid-study.cert",
    "src/main/scala/prism/study/GridInterpolation.scala",
    "src/main/scala/prism/study/GridCertificate.scala",
    "src/main/scala/prism/study/GridCertificateCodec.scala",
    "src/main/scala/prism/study/GridPowerPolynomial.scala",
    "src/main/scala/prism/study/GridAmplification.scala",
    "src/main/scala/prism/study/GridDegreeWitness.scala",
    "src/main/scala/prism/study/GridDegreeWitnessCodec.scala",
    "src/main/scala/prism/study/GridStudyMain.scala",
    "src/test/scala/prism/study/GridInterpolationSuite.scala",
    "src/test/scala/prism/study/GridCertificateSuite.scala",
    "src/test/scala/prism/study/GridCertificateCodecSuite.scala",
    "src/test/scala/prism/study/GridPowerPolynomialSuite.scala",
    "src/test/scala/prism/study/GridAmplificationSuite.scala",
    "src/test/scala/prism/study/GridDegreeWitnessSuite.scala",
    "src/test/scala/prism/study/GridDegreeWitnessCodecSuite.scala",
    "src/test/scala/prism/study/GridStudyMainSuite.scala",
    "src/test/scala/prism/study/GridStudyHardSuite.scala",
    "scripts/package-grid-study.py",
)


def digest(payload):
    return hashlib.sha256(payload).hexdigest()


def create(output):
    entries = {name: (ROOT / name).read_bytes() for name in FILES}
    entries["MANIFEST.sha256"] = "".join(
        f"{digest(data)}  {name}\n" for name, data in sorted(entries.items())
    ).encode("ascii")
    with tarfile.open(output, "w", format=tarfile.USTAR_FORMAT) as archive:
        for name, data in sorted(entries.items()):
            info = tarfile.TarInfo(name)
            info.size = len(data)
            info.mode = 0o644
            info.mtime = info.uid = info.gid = 0
            archive.addfile(info, io.BytesIO(data))
    print(f"{digest(output.read_bytes())}  {output}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("output", type=Path)
    create(parser.parse_args().output)
