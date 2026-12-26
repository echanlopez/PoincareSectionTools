![License](https://img.shields.io/badge/license-MIT-blue.svg)
![Wolfram Language](https://img.shields.io/badge/Wolfram%20Language-15.0%2B-red.svg)
[![arXiv](https://img.shields.io/badge/arXiv-2609.16715-b31b1b.svg)](https://arxiv.org/abs/2609.16715)

# PoincareSectionTools

<p align="center"><img src="assets/poincaresectiontools_logo.png" alt="PoincareSectionTools" width="100%"></p>

Poincaré sections of Hamiltonian systems with two degrees of freedom in Wolfram Language: state reconstruction, return maps, periodic orbits, chaos indicators and an interactive panel.

> **Status:** version 0.1.0, in preparation. The code and its documentation are complete and tested. The paclet is not published in the Wolfram Paclet Repository.

## Contents

- [Overview](#overview)
- [Mathematical background](#mathematical-background)
- [Requirements](#requirements)
- [Installation](#installation)
- [Basic usage](#basic-usage)
- [The interactive panel](#the-interactive-panel)
- [Gallery](#gallery)
- [Functions](#functions)
- [How reliable is a result](#how-reliable-is-a-result)
- [Tests and validation](#tests-and-validation)
- [Limitations](#limitations)
- [Future scope](#future-scope)
- [Citation](#citation)
- [Historical background](#historical-background)
- [License](#license)

## Overview

A point of a Poincaré section does not determine a state of the system: one coordinate is missing, and it must be recovered from the energy. PoincareSectionTools does this step explicitly. It finds all the values of the missing coordinate, says how reliable the list is, and chooses one by the direction in which the orbit crosses the section.

- **An orbit remembers its system.** The functions that receive both check that they belong together.
- **Crossings are integrated once.** Return maps, recurrence, rotation numbers and dimensions use the stored crossings.
- **Every result says how reliable it is**, from exact to estimated.
- **Work is not lost.** A project writes each operation to a journal and is recovered after an interruption.

## Mathematical background

Let $H$ be a Hamiltonian with two degrees of freedom and let $\Sigma$ be the section $q_1=0$ of the energy surface $H=E$. Over a point $(q_2,p_2)$ of the plane, the missing momentum $p_1$ is a root of

$$
H(0,q_2,p_1,p_2)=E .
$$

The points with at least one real root form the **admissible region**. Two roots coincide on the **discriminant**

$$
H=E,\qquad \frac{\partial H}{\partial p_1}=0 ,
$$

which contains the boundary of the region. Away from it, the return map $P$ preserves the induced symplectic form, so its Jacobian matrix $M$ at a periodic point satisfies

$$
M^{\mathsf T}\,\Omega\,M=\Omega,\qquad \det M=1 ,
$$

and its trace decides the linear stability: elliptic for $|\operatorname{tr}M|<2$ and hyperbolic for $|\operatorname{tr}M|>2$.

The geometry of this reconstruction is studied in E. Chan-López, *Reconstruction through a coisotropic reduction: the missing momentum on a Poincaré section as a branched covering*, [arXiv:2609.16715](https://arxiv.org/abs/2609.16715) (2026).

## Requirements

Wolfram Language 15.0 or later. There are no other dependencies.

## Installation

From a copy of this repository:

```wolfram
PacletDirectoryLoad["path/to/PoincareSectionTools/PacletSource"];
Needs["EChanLopez`PoincareSectionTools`"]
```

From a `.paclet` file:

```wolfram
PacletInstall["path/to/EChanLopez__PoincareSectionTools-0.1.0.paclet"];
Needs["EChanLopez`PoincareSectionTools`"]
```

## Basic usage

Define a system with its equations, its Hamiltonian, the energy, the section and the plane:

```wolfram
hh = PoincareSystem[
   {x'[t] == px[t], px'[t] == -x[t] - 2 x[t] y[t],
    y'[t] == py[t], py'[t] == -y[t] - x[t]^2 + y[t]^2},
   (px[t]^2 + py[t]^2 + x[t]^2 + y[t]^2)/2 + x[t]^2 y[t] - y[t]^3/3,
   1/8, t, x[t], {y[t], py[t]}];
```

Integrate orbits and draw their sections:

```wolfram
orbits = PoincareOrbits[hh, Table[{y0, 0.}, {y0, -0.4, 0.6, 0.05}], 800];
PoincareSectionPlot[orbits]
```

Find a periodic orbit and follow it in the energy:

```wolfram
p = First[PoincarePeriodicOrbits[hh, {{0., 0.25}, 1}]["Orbits"]];
PoincareEnergyContinuationPlot[PoincareEnergyContinuation[p, Range[0.126, 0.165, 0.001]]]
```

Distinguish a regular and a chaotic orbit:

```wolfram
Map[PoincareChaosIndicators[PoincareOrbit[hh, #, 1500]]["Classification"] &, {{0.1, 0.}, {-0.25, 0.}}]
(* {"Regular", "Chaotic"} *)
```

The notebook [`Examples/PoincareSectionTools_Examples.nb`](Examples/PoincareSectionTools_Examples.nb) studies four systems: Hénon-Heiles, the swing-spring, the double square pendulum and the flail triple pendulum.

## The interactive panel

```wolfram
ClickPoincarePlot2D[hh, 600]
```

<p align="center"><img src="docs/images/panel_double_square_pendulum.png" alt="Panel with the double square pendulum" width="820"></p>
<p align="center"><b>The double square pendulum of Rafat, Wheatland and Bedding in the panel.</b></p>

| Action | Effect |
|---|---|
| Click | Starts an orbit; clicks made during an integration wait in a queue |
| Shift + click | Selects the nearest orbit |
| Ctrl + drag | Zoom |
| Ctrl + Shift + click | Restores the range |
| Menu *Analysis* | Applies the analyses to the selected orbit |
| Menu *Copy* | Copies the initial points, the initial states, one orbit or all the data |
| Menu *Project* | Saves, exports and opens projects |

After the first click, the project is saved in a folder next to the notebook. The panel restores it in a new kernel without integrating again.

## Gallery

| | |
|---|---|
| <img src="docs/images/henon_heiles_section.png" width="400" alt="Section of the Hénon-Heiles system"><br>Hénon-Heiles system at the energy 1/8, with its main periodic orbits | <img src="docs/images/panel_flail_triple_pendulum.png" width="400" alt="Panel with the flail triple pendulum"><br>Flail triple pendulum of Przybylska and Szumiński |
| <img src="docs/images/energy_continuation.png" width="400" alt="Trace of a family of periodic orbits"><br>Trace of the monodromy matrix along a family of periodic orbits | <img src="docs/images/chaos_indicators.png" width="400" alt="Chaos indicators"><br>Indicators of a chaotic orbit |

## Functions

| Subject | Functions |
|---|---|
| Systems and orbits | `PoincareSystem`, `PoincareOrbit`, `PoincareOrbits`, `ExtendPoincareOrbit`, `PoincareReturnMap`, `PoincareOrbitData` |
| Reconstruction and geometry | `PoincareInitialState`, `PoincareAdmissibleRegion`, `PoincareDiscriminant`, `PoincareReconstructionDiagnostics`, `PoincareInducedSymplecticForm` |
| Periodic orbits | `PoincarePeriodicOrbitCandidates`, `PoincarePeriodicOrbits`, `PoincareMonodromyMatrix`, `PoincarePeriodicOrbitStability`, `PoincareMonodromyValidation`, `PoincareEnergyContinuation` |
| Chaos indicators | `PoincareChaosIndicators`, `PoincareLyapunovExponent`, `PoincareMEGNO`, `PoincareSALI`, `PoincareGALI` |
| Analysis of an orbit | `PoincareRecurrenceStatistics`, `PoincareRotationNumber`, `PoincareBoxCountingDimension`, `PoincareFillFraction`, `PoincareOrbitRevalidation` |
| Plots and reports | `PoincareSectionPlot`, `PoincareReturnMapPlot`, `PoincareDiscriminantPlot`, `PoincareChaosPlot`, `PoincareEnergyContinuationPlot`, `PoincareOrbitReport` |
| Panel and projects | `ClickPoincarePlot2D`, `PoincareProject`, `PoincareProjectSave`, `PoincareProjectOpen` |

Each function has a reference page with evaluated examples, and the guide *Poincaré Section Tools* and the note *Exploring a Poincaré Section* are in the documentation of the paclet.

## How reliable is a result

| Value of `"Reliability"` | Meaning |
|---|---|
| `"Exact"` | Found by exact algebra |
| `"IntervalEnclosure"` | Proved with interval arithmetic |
| `"NumericallyValidated"` | Computed numerically and checked |
| `"Estimated"` | Depends on a sample, a grid or a finite time |
| `"Undetermined"` | Not enough information; no conclusion is given |

## Tests and validation

```text
wolfram -script PacletSource/Tests/RunTests.wl
```

The 231 tests cover the reconstruction, the integrations, the analyses, the recovery of projects and the panel.

## Limitations

- Only systems with two degrees of freedom.
- The class of an orbit given by the chaos indicators is an estimate for a finite time, not a proof.
- The positions of a chaotic orbit cannot be trusted for long times. `PoincareOrbitRevalidation` tells for how many returns they can.
- The box-counting dimension needs thousands of crossings.

## Future scope

Later versions may add further diagnostics computed from the stored crossings of an orbit, without new integrations.

## Citation

See [`CITATION.cff`](CITATION.cff).

## Historical background

The interactive function `ClickPoincarePlot2D` has a published antecedent of the same name in the Wolfram Function Repository, contributed by E. Chan-López, Héctor Argote Morales, Wojciech Szumiński and Víctor Castellanos (version 2.0.0, 14 March 2025): <https://resources.wolframcloud.com/FunctionRepository/resources/ClickPoincarePlot2D/>. PoincareSectionTools is an independent development by E. Chan-López.

## License

MIT license, © 2026 Ramón Eduardo Chan López. See [`LICENSE`](LICENSE).
