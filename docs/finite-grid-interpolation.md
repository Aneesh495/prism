# Exact finite integer-grid interpolation study

This standalone Scala 3 mathematical study does not change the production
dataflow or semiring runtime. Given complete observations on a rectangular
integer grid with one to four axes, widths 1–8, it reconstructs the unique
polynomial with individual degrees below those widths, expressed in the
tensor Newton binomial basis. Coefficients are arbitrary-precision integers.
Axis 0 varies fastest; generalized binomial evaluation works at signed integer
points. Input observations are limited to 256-bit magnitudes; the 300-bit
coefficient bound covers all differences on the maximum grid.

The native tensor algorithm takes O(N × sum of axis widths) arithmetic
operations and O(N) storage. Its degree witness is obtained from highest
nonzero basis orders, not an approximate numerical test. Tests use independent
power-basis formulas, a 4096-cell four-dimensional case and signed off-grid
evaluation; they do not imply a unique polynomial outside the declared
degree bounds. Detached certificates store the original observations, every Newton
coefficient, degree vector (or zero), and the nonzero coefficient count. The
independent verifier recomputes coefficients by an alternating binomial sum
with Pascal rows and checks all claims, including the zero case. The canonical
six-line text format is `PRISM-GRID-1`, comma-separated widths, observations,
coefficients, degrees (`zero` for the zero polynomial), and nonzero count.
Each line ends with LF; signed integers have a unique decimal representation.
The mathematical certificate is verified on decode; malformed or contradictory
witnesses do not produce a result. Next: exact rational power-basis and mixed
partial identities, held-out lower-degree counterexamples, offline CLI, hard
acceptance and reproducible source package.

### Exact monomial form and calculus

The standalone `GridPowerPolynomial.convert` performs a separable triangular change of basis using factorial-scaled falling factorials, retaining a canonical common denominator. It supports exact rational evaluation and mixed partial derivatives, including identically zero derivatives. No production dataflow changes. Native tests compare independent signed monomials, fractional binomial coefficients, rational points, and a four-axis 200-bit tensor.

### Offline held-out degree witnesses

A lower componentwise bound selects the prefix grid with widths bound + 1. The corresponding tensor interpolant is unique within that degree class. A mismatching held-out value refutes the bound without assuming anything about unobserved coordinates. The witness is independently replayed by exact tensor Lagrange weights against the supplied observation values.

Run the bundled finite example with the Scala entrypoint:

```sh
sbt -batch "runMain prism.study.GridStudyMain inspect examples/finite-grid-study.cert"
sbt -batch "runMain prism.study.GridStudyMain bound examples/finite-grid-study.cert 1"
```

The example has observations 0, 1, 2, 100. A linear prefix predicts 3 at the held-out fourth point, refuting degree one. The certificate is first independently replayed; monomial coefficients are printed as integer numerators over the reported common denominator. These are bounded, standalone mathematical claims, not guarantees about production dataflow.

### Reproducible standalone Scala source package

`python3 scripts/package-grid-study.py grid-study.tar` creates an uncompressed source archive with sorted members, normalized metadata and a SHA-256 manifest. The package contains just the finite mathematical study, its native suites, Scala build files, the fixture, docs, and the packaging tool. It is not a bundled JVM or dependency cache: a clean build requires the pinned Scala/sbt toolchain and resolved dependencies. Hosted acceptance independently verifies the manifest, runs its suites and actual example outside the original checkout, and compares a third archive made from relocated sources byte-for-byte.

### Detached degree refutation

For a bound that does not fit the finite grid, preserve the held-out refutation separately and independently replay it later:

```sh
sbt "runMain prism.study.GridStudyMain witness examples/finite-grid-study.cert 1 /tmp/prism-degree.cert"
sbt "runMain prism.study.GridStudyMain verify examples/finite-grid-study.cert /tmp/prism-degree.cert"
```

The output path must not already exist. Replay verifies the original full canonical finite grid, then independently recomputes the held-out prediction by tensor Lagrange interpolation. A different grid, even one sharing the training prefix and challenged observation, cannot reuse that detached record. The digest identifies the mathematical input; it is not a signature or claim of authenticity. Bounds that fit have no refutation to export; the existing `bound` command reports `fits=true`. The result concerns only the supplied finite observations.
