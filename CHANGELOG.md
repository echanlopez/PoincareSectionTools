# Changelog

The format follows [Keep a Changelog](https://keepachangelog.com/) and the versions follow [Semantic Versioning](https://semver.org/).

## [0.1.2] - 2026-12-31

### Fixed

- `PoincareMonodromyValidation` with the method `"ToleranceRefinement"`, the default one, used as reference an integration with the same goals as the orbit, so its differences were zero by construction. The reference now has a stricter goal and half of the maximum step, and the differences show also the error of the position of the orbit. The monodromy matrices and the method `"FiniteDifferences"` were not affected.

### Added

- The page of `PoincareMonodromyValidation` has a section *Scope* with an orbit of period 5.

## [0.1.1] - 2026-12-27

The functions, their options and their results are the same as in version 0.1.0.

### Changed

- The images of the documentation have fewer pixels. In the first publication, the server of the Wolfram Paclet Repository generated the web pages of 10 of the 37 functions and left the rest empty.
- `docs/reference/BuildReference.wl` limits the size of the images when the pages are built.

## [0.1.0] - 2026-12-26

First release.

### Added

- `PoincareSystem`, `PoincareInitialState`, `PoincareOrbit`, `PoincareOrbits`, `ExtendPoincareOrbit`, `PoincareReturnMap` and the object `PoincareOrbitData`.
- Every result says how reliable it is: `"Exact"`, `"IntervalEnclosure"`, `"NumericallyValidated"`, `"Estimated"` or `"Undetermined"`.
- An orbit remembers its system. A function called with a system and an orbit checks that they belong together, and that the equations conserve the Hamiltonian.
- `PoincareOrbits` can integrate in parallel.
- Sections, planes and conditions of a general form. The section can be the zero level of a function of one variable, such as `Sin[q[t]]`; the plane can be given by two expressions of the phase variables; and the option `"SectionCondition"` selects the crossings. Periodic coordinates are given with `"ProjectionPeriods"`.
- `"InitialBranch" -> Automatic` takes the lift that crosses the section forward, or backward if the condition excludes the forward one.
- Periodic orbits: `PoincarePeriodicOrbitCandidates`, `PoincarePeriodicOrbits`, `PoincareMonodromyMatrix`, `PoincarePeriodicOrbitStability`, `PoincareMonodromyValidation`.
- Chaos indicators: `PoincareChaosIndicators`, `PoincareLyapunovExponent`, `PoincareMEGNO`, `PoincareSALI`, `PoincareGALI`.
- Geometry of the section: `PoincareAdmissibleRegion`, `PoincareDiscriminant`, `PoincareReconstructionDiagnostics`, `PoincareInducedSymplecticForm`.
- Analysis: `PoincareRecurrenceStatistics`, `PoincareRotationNumber`, `PoincareBoxCountingDimension`, `PoincareFillFraction`, `PoincareEnergyContinuation`, `PoincareOrbitRevalidation`.
- Projects: `PoincareProject`, `PoincareProjectSave`, `PoincareProjectOpen`. A project is a folder with a journal: each operation is written and checked before the next one, so an interruption loses at most the operation in progress. A project open in another session is read only.
- Plots: `PoincareSectionPlot`, `PoincareReturnMapPlot`, `PoincareDiscriminantPlot`, `PoincareChaosPlot`, `PoincareEnergyContinuationPlot`, and `PoincareOrbitReport`.
- The interactive panel `ClickPoincarePlot2D`, with a menu to copy the initial points, the initial states, one orbit or all the data. It has a fixed size and restores its orbits in a new kernel without integrating again. A click made during an integration waits in a queue with its own point.
- Documentation: a reference page for each of the 37 functions, a guide, a tutorial and a notebook with four systems. The texts explain the physics of the examples and cite the literature with its DOI. All the examples are evaluated when the pages are built from `docs/reference`.

### Numerical design

- Orbits and chaos indicators are integrated with an explicit Runge-Kutta method of order 8. The goals of the orbits are 12 digits.
- The panel draws the crossings with the graphics primitive `Point`, in layers: selecting an orbit, dragging and zooming do not evaluate the orbits again, and a new orbit evaluates only its block of 25. `Validation/MeasureRendering.wl` compares `Point` with `ListPlot`.
- The number of roots is certified only by a valid interval enclosure, on a domain where the energy relation is real. A change of sign across a pole is not a root.
- For strictly convex coercive fibres that are not polynomial, the discriminant is the zero level of the minimum over the fibre.
- `PoincareFillFraction` uses the same boxes for the orbit and for the admissible region, so it does not depend on the shape of the range.
- `PoincareOrbitRevalidation` covers an extended orbit up to its final time, and uses more than machine precision when the goals exceed 13 digits.
- The energy error of an orbit always includes its initial and final states.
