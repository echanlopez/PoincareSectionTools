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

- Sections, planes and conditions of a general form. The section can be the zero level of a function of one variable, such as `Sin[q[t]]`; the plane can be given by two expressions of the phase variables; and the option `"SectionCondition"` selects the crossings. Periodic coordinates are given with `"ProjectionPeriods"`.
- `"InitialBranch" -> Automatic` takes the lift that crosses the section forward, or backward if the condition excludes the forward one.
- Projects: `PoincareProject`, `PoincareProjectSave`, `PoincareProjectOpen`. A project is a folder with a journal: each operation is written and checked before the next one, so an interruption loses at most the operation in progress. A project open in another session is read only.
- Plots: `PoincareSectionPlot`, `PoincareReturnMapPlot`, `PoincareDiscriminantPlot`, `PoincareChaosPlot`, `PoincareEnergyContinuationPlot`, and `PoincareOrbitReport`.
- The interactive panel `ClickPoincarePlot2D`, with a menu to copy the initial points, the initial states, one orbit or all the data. It has a fixed size, restores its orbits in a new kernel without integrating again, and draws each kind of content in its own layer: selecting an orbit, dragging and zooming do not evaluate the orbits, and a new orbit evaluates only its block of 25.

- Documentation: a reference page for each of the 37 functions, a guide, a tutorial and a notebook with four systems. The texts explain the physics of the examples and cite the literature with its DOI. All the examples are evaluated when the pages are built from `docs/reference`.
