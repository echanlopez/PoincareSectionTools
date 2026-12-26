# Changelog

The format follows [Keep a Changelog](https://keepachangelog.com/) and the versions follow [Semantic Versioning](https://semver.org/).

## [Unreleased] 0.1.0

### Added

- `PoincareSystem`, `PoincareInitialState`, `PoincareOrbit`, `PoincareOrbits`, `ExtendPoincareOrbit`, `PoincareReturnMap` and the object `PoincareOrbitData`.
- Every result says how reliable it is: `"Exact"`, `"IntervalEnclosure"`, `"NumericallyValidated"`, `"Estimated"` or `"Undetermined"`.
- An orbit remembers its system. A function called with a system and an orbit checks that they belong together.
- `PoincareOrbits` can integrate in parallel.
- Periodic orbits: `PoincarePeriodicOrbitCandidates`, `PoincarePeriodicOrbits`, `PoincareMonodromyMatrix`, `PoincarePeriodicOrbitStability`, `PoincareMonodromyValidation`.
- Chaos indicators: `PoincareChaosIndicators`, `PoincareLyapunovExponent`, `PoincareMEGNO`, `PoincareSALI`, `PoincareGALI`.
- Geometry of the section: `PoincareAdmissibleRegion`, `PoincareDiscriminant`, `PoincareReconstructionDiagnostics`, `PoincareInducedSymplecticForm`.
- Analysis: `PoincareRecurrenceStatistics`, `PoincareRotationNumber`, `PoincareBoxCountingDimension`, `PoincareFillFraction`, `PoincareEnergyContinuation`, `PoincareOrbitRevalidation`.
- For strictly convex coercive fibres that are not polynomial, the discriminant is computed as the zero level of the minimum over the fibre.
