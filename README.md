<p align="center"><img src="assets/poincaresectiontools_logo.png" alt="PoincareSectionTools" width="100%"></p>

# PoincareSectionTools

Poincaré sections of Hamiltonian systems with two degrees of freedom in Wolfram Language: state reconstruction, return maps, periodic orbits and chaos indicators.

> **In development.** The numerical core, the analyses, the projects, the plots and the interactive panel are written and tested. The documentation is not included yet. The paclet is not published in the Wolfram Paclet Repository.

## What it computes

| Subject | Functions |
|---|---|
| Systems and orbits | `PoincareSystem`, `PoincareInitialState`, `PoincareOrbit`, `PoincareOrbits`, `ExtendPoincareOrbit`, `PoincareReturnMap` |
| Periodic orbits | `PoincarePeriodicOrbitCandidates`, `PoincarePeriodicOrbits`, `PoincareMonodromyMatrix`, `PoincarePeriodicOrbitStability`, `PoincareMonodromyValidation` |
| Chaos indicators | `PoincareChaosIndicators`, `PoincareLyapunovExponent`, `PoincareMEGNO`, `PoincareSALI`, `PoincareGALI` |
| Geometry of the section | `PoincareAdmissibleRegion`, `PoincareDiscriminant`, `PoincareReconstructionDiagnostics`, `PoincareInducedSymplecticForm` |
| Analysis | `PoincareRecurrenceStatistics`, `PoincareRotationNumber`, `PoincareBoxCountingDimension`, `PoincareFillFraction`, `PoincareEnergyContinuation`, `PoincareOrbitRevalidation` |
| Plots | `PoincareSectionPlot`, `PoincareReturnMapPlot`, `PoincareDiscriminantPlot`, `PoincareChaosPlot`, `PoincareEnergyContinuationPlot`, `PoincareOrbitReport` |
| Projects | `PoincareProject`, `PoincareProjectSave`, `PoincareProjectOpen` |
| Interactive panel | `ClickPoincarePlot2D` |

An orbit object keeps its crossings, so the analyses that only need them do not integrate again.

## Example

```wolfram
PacletDirectoryLoad["path/to/PoincareSectionTools/PacletSource"];
Needs["EChanLopez`PoincareSectionTools`"]

henonHeiles = PoincareSystem[
   {x'[t] == px[t], px'[t] == -x[t] - 2 x[t] y[t],
    y'[t] == py[t], py'[t] == -y[t] - x[t]^2 + y[t]^2},
   (px[t]^2 + py[t]^2 + x[t]^2 + y[t]^2)/2 + x[t]^2 y[t] - y[t]^3/3,
   1/8, t, x[t], {y[t], py[t]}];

orbit = PoincareOrbit[henonHeiles, {0.1, 0.05}, 300];
orbit["Summary"]
PoincareSectionPlot[henonHeiles, orbit]

ClickPoincarePlot2D[henonHeiles, 300]

PoincareChaosIndicators[orbit]["Classification"]
PoincarePeriodicOrbits[henonHeiles, {{0.3, 0.}, 1}]["Orbits"]
```

## Tests

```text
wolfram -script PacletSource/Tests/RunTests.wl
```

## Mathematical background

On the section $q_1=0$ with energy $E$, the momentum $p_1$ is recovered from

$$H(0,q_2,p_1,p_2)=E.$$

The number of solutions, the branch that crosses the section forward and the curve where two solutions coincide are studied in

- E. Chan-López, *Reconstruction through a coisotropic reduction: the missing momentum on a Poincaré section as a branched covering*, [arXiv:2609.16715](https://arxiv.org/abs/2609.16715) (2026).

## Future scope

Later versions may add further diagnostics computed from the stored crossings of an orbit, without new integrations.

## Requirements and license

Wolfram Language 15.0 or later. MIT license, © 2026 Ramón Eduardo Chan López.

## Historical background

The interactive function `ClickPoincarePlot2D` has a published antecedent of the same name in the Wolfram Function Repository, contributed by E. Chan-López, Héctor Argote Morales, Wojciech Szumiński and Víctor Castellanos (version 2.0.0, 14 March 2025): <https://resources.wolframcloud.com/FunctionRepository/resources/ClickPoincarePlot2D/>. PoincareSectionTools is an independent development by E. Chan-López.
