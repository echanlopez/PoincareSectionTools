![License](https://img.shields.io/badge/license-MIT-blue.svg)
[![Release](https://img.shields.io/badge/release-v0.1.2-blue.svg)](https://github.com/echanlopez/PoincareSectionTools/releases/tag/v0.1.2)
![Wolfram Language](https://img.shields.io/badge/Wolfram%20Language-15.0%2B-red.svg)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25673730.svg)](https://doi.org/10.5281/zenodo.25673730)
[![Wolfram Paclet Repository](https://img.shields.io/badge/Wolfram%20Paclet%20Repository-EChanLopez%2FPoincareSectionTools-dd1100.svg?logo=data%3Aimage%2Fsvg%2Bxml%3Bbase64%2CPHN2ZyB2aWV3Qm94PSIwIDAgMTYgMTYiIHhtbG5zPSJodHRwOi8vd3d3LnczLm9yZy8yMDAwL3N2ZyI%2BPHBhdGggZD0iTTguMiAxNS40N1Y4LjExbDEuNTktLjkyIDQuNzgtMi43NnY3LjM2Wk0xLjQyIDQuNDMgNi4yMSA3LjJsMS42LjkydjcuMzZMMS40MyAxMS44Wk04IC40Mmw2LjM3IDMuNjhMOS42IDYuODYgOCA3Ljc4bC0xLjYtLjkyTDEuNjQgNC4xWm02Ljg2IDMuNUw4LjEuMDNhLjIuMiAwIDAgMC0uMiAwbC02Ljc2IDMuOWEuMi4yIDAgMCAwLS4xLjE4djcuOGMwIC4wNy4wNC4xNC4xLjE3bDYuNzYgMy45YS4yLjIgMCAwIDAgLjIgMGw2Ljc2LTMuOWEuMi4yIDAgMCAwIC4xLS4xN1Y0LjFhLjIuMiAwIDAgMC0uMS0uMTciIGZpbGw9IiNmNTgxMzQiLz48cGF0aCBkPSJtMS45OCA1LjM4IDUuMjggMy4wNXY2LjFsLTUuMjgtMy4wNVoiIGZpbGw9IiM4ZWFjY2YiLz48cGF0aCBkPSJNMTQuMDIgNS4zOHY2LjFsLTUuMjggMy4wNXYtNi4xWiIgZmlsbD0iI2E5Y2Q5MiIvPjxwYXRoIGQ9Im04IDEuMDUgNS4yOCAzLjA1TDggNy4xNSAyLjcyIDQuMVoiIGZpbGw9IiNiMDk3Y2YiLz48L3N2Zz4%3D)](https://resources.wolframcloud.com/PacletRepository/resources/EChanLopez/PoincareSectionTools/)
[![arXiv](https://img.shields.io/badge/arXiv-2609.16715-5b6b7b.svg)](https://arxiv.org/abs/2609.16715)

# PoincareSectionTools

<p align="center"><img src="assets/poincaresectiontools_logo.png" alt="PoincareSectionTools" width="100%"></p>

**Cover.** Section $x=0$ of the swing-spring, an elastic pendulum in $1:2$ resonance between its swinging and springing modes, at the energy $E=0.84$.

<p align="center">
  <a href="https://resources.wolframcloud.com/PacletRepository/resources/EChanLopez/PoincareSectionTools/"><img src="https://www.wolframcloud.com/obj/resourcesystem/webresources/PacletRepository/5.0.0/favicon/apple-touch-icon.png" alt="Wolfram Language Paclet Repository" width="64"></a><br>
  <b>Published in the <a href="https://resources.wolframcloud.com/PacletRepository/resources/EChanLopez/PoincareSectionTools/">Wolfram Language Paclet Repository</a></b>
</p>

The missing coordinate of each point of the section is recovered from the energy, and every reconstruction says how reliable it is. An orbit keeps its crossings, so return maps, recurrence and rotation numbers use them without integrating again. An interactive panel explores the section with the mouse and saves the work in projects.

> **Status:** version [0.1.2](https://github.com/echanlopez/PoincareSectionTools/releases/tag/v0.1.2). The paclet is published in the [Wolfram Language Paclet Repository](https://resources.wolframcloud.com/PacletRepository/resources/EChanLopez/PoincareSectionTools/) as version 1.0.1, which has the code of v0.1.1.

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
- [Performance](#performance)
- [Tests and validation](#tests-and-validation)
- [Limitations](#limitations)
- [Future scope](#future-scope)
- [References](#references)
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
M^{\mathsf T} \Omega M=\Omega,\qquad \det M=1 ,
$$

and its trace decides the linear stability: elliptic for $|\mathrm{tr} M|<2$ and hyperbolic for $|\mathrm{tr} M|>2$.

The section turns the flow into an area-preserving map of the plane. An orbit that covers an invariant torus leaves a closed curve, a periodic orbit leaves isolated points, and a chaotic orbit leaves points scattered over an area [1, 2]. Chaotic orbits are recognized by the growth of small deviations, which follow the variational equations $\dot u=A(t) u$: exponential for them and linear for regular ones [3–6].

The geometry of the reconstruction of the missing coordinate is studied in [7].

## Requirements

Wolfram Language 15.0 or later. There are no other dependencies.

## Installation

From the [Wolfram Language Paclet Repository](https://resources.wolframcloud.com/PacletRepository/resources/EChanLopez/PoincareSectionTools/):

```wolfram
PacletInstall["EChanLopez/PoincareSectionTools"];
Needs["EChanLopez`PoincareSectionTools`"]
```

From a copy of this repository:

```wolfram
PacletDirectoryLoad["path/to/PoincareSectionTools/PacletSource"];
Needs["EChanLopez`PoincareSectionTools`"]
```

From the `.paclet` file attached to the [release](https://github.com/echanlopez/PoincareSectionTools/releases/tag/v0.1.2):

```wolfram
PacletInstall["path/to/EChanLopez__PoincareSectionTools-0.1.2.paclet"];
Needs["EChanLopez`PoincareSectionTools`"]
```

### Version numbers

The Paclet Repository has its own numbering, which starts at 1.0.0. Versions in the same row have the same code.

| GitHub and Zenodo | Wolfram Language Paclet Repository |
|---|---|
| v0.1.1 | 1.0.1 |
| v0.1.0 | 1.0.0 |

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

The notebook [`Examples/PoincareSectionTools_Examples.nb`](Examples/PoincareSectionTools_Examples.nb) studies four systems: Hénon-Heiles, the swing-spring, the double square pendulum and the flail triple pendulum. The reference page of `ClickPoincarePlot2D` adds a Rydberg atom near the surface of a topological insulator [14].

## The interactive panel

```wolfram
ClickPoincarePlot2D[hh, 600]
```

<p align="center"><img src="docs/images/panel_double_square_pendulum.png" alt="Panel with the double square pendulum" width="820"></p>
<p align="center"><b>The double square pendulum of Rafat, Wheatland and Bedding [11] in the panel.</b></p>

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
| <img src="docs/images/henon_heiles_section.png" width="400" alt="Section of the Hénon-Heiles system"><br>Hénon-Heiles system at the energy 1/8, with its main periodic orbits | <img src="docs/images/panel_flail_triple_pendulum.png" width="400" alt="Panel with the flail triple pendulum"><br>Flail triple pendulum of Przybylska and Szumiński [12] |
| <img src="docs/images/energy_continuation.png" width="400" alt="Trace of a family of periodic orbits"><br>Trace of the monodromy matrix along a family of periodic orbits [9, 10] | <img src="docs/images/chaos_indicators.png" width="400" alt="Chaos indicators"><br>Indicators of a chaotic orbit |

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

## Performance

### Efficient orbit rendering

The interactive panel draws the crossings with the graphics primitive `Point`, instead of building a `ListPlot` again in each dynamic update. This reduces the cost of redrawing the section as new orbits are added.

| Orbits on the section | Crossings | `ListPlot` | `Point` |
|---|---|---|---|
| 64 | 18 863 | 217 ms | 46 ms |
| 300 | 89 504 | 3.8 s | 0.10 s |

Both approaches draw the same orbits with the same colors, point size, range and image size. The times go from the computation in the kernel to the drawn image, and each one is the median of nine repetitions in Wolfram Language 15.0.1 for Windows. `Validation/MeasureRendering.wl` repeats the measurement.

## Tests and validation

```text
wolfram -script PacletSource/Tests/RunTests.wl
```

The 232 tests cover the reconstruction, the integrations, the analyses, the recovery of projects and the panel. The script of `Validation` measures the drawing.

## Limitations

- Only systems with two degrees of freedom.
- The class of an orbit given by the chaos indicators is an estimate for a finite time, not a proof.
- The positions of a chaotic orbit cannot be trusted for long times. `PoincareOrbitRevalidation` tells for how many returns they can.
- The box-counting dimension needs thousands of crossings.

## Future scope

The next version will classify orbits from their stored crossings, without new integrations and without the variational equations. Its functions are written and in testing, and they will be published together with the manuscript that supports them:

> E. Chan-López and A. Martín-Ruiz, *Local covariance geometry of Poincaré-section orbits*, in preparation.

An orbit on a section is both a sequence of iterates and a set of points in the plane, and the classifier reads it in both ways:

- **Frequency.** The dominant frequency of an orbit is compared between its two halves, as in the frequency analysis of Laskar. It is constant on an invariant curve and changes along a chaotic orbit.
- **Geometry.** The covariance of the nearest neighbors of each crossing tells whether the orbit looks locally like a curve or like a region.
- **Label.** If both readings agree, the orbit is labelled regular or chaotic. If they do not, the disagreement has a label of its own, for example for an orbit that sticks to the border of an island before it leaves.

The version will also include:

- profiles of the frequency and of the geometry along an orbit, which show when a sticky orbit leaves an island;
- the curvature of an invariant curve, estimated at each crossing;
- reference values of the geometric statistic for a region and for a curve;
- plots of the classified orbits, and the colors of the classes in the interactive panel;
- the same analyses for the iterates of any map of the plane.

These labels will be estimates from a finite number of crossings, like those of the chaos indicators, and not proofs.

## References

1. M. Hénon and C. Heiles, The applicability of the third integral of motion: some numerical experiments, *The Astronomical Journal* **69** (1964) 73–79. [DOI: 10.1086/109234](https://doi.org/10.1086/109234)
2. V. I. Arnold, *Mathematical Methods of Classical Mechanics*, 2nd ed., Springer (1989). [DOI: 10.1007/978-1-4757-2063-1](https://doi.org/10.1007/978-1-4757-2063-1)
3. G. Benettin, L. Galgani, A. Giorgilli and J.-M. Strelcyn, Lyapunov characteristic exponents for smooth dynamical systems and for Hamiltonian systems; a method for computing all of them. Part 1: Theory, *Meccanica* **15** (1980) 9–20. [DOI: 10.1007/BF02128236](https://doi.org/10.1007/BF02128236)
4. P. M. Cincotta, C. M. Giordano and C. Simó, Phase space structure of multi-dimensional systems by means of the mean exponential growth factor of nearby orbits, *Physica D* **182** (2003) 151–178. [DOI: 10.1016/S0167-2789(03)00103-9](https://doi.org/10.1016/S0167-2789%2803%2900103-9)
5. Ch. Skokos, Alignment indices: a new, simple method for determining the ordered or chaotic nature of orbits, *Journal of Physics A* **34** (2001) 10029–10043. [DOI: 10.1088/0305-4470/34/47/309](https://doi.org/10.1088/0305-4470/34/47/309)
6. Ch. Skokos, T. C. Bountis and Ch. Antonopoulos, Geometrical properties of local dynamics in Hamiltonian systems: the Generalized Alignment Index (GALI) method, *Physica D* **231** (2007) 30–54. [DOI: 10.1016/j.physd.2007.04.004](https://doi.org/10.1016/j.physd.2007.04.004)
7. E. Chan-López, Reconstruction through a coisotropic reduction: the missing momentum on a Poincaré section as a branched covering, arXiv:2609.16715 (2026). [DOI: 10.48550/arXiv.2609.16715](https://doi.org/10.48550/arXiv.2609.16715)
8. M. Hénon, On the numerical computation of Poincaré maps, *Physica D* **5** (1982) 412–414. [DOI: 10.1016/0167-2789(82)90034-3](https://doi.org/10.1016/0167-2789%2882%2990034-3)
9. J. M. Greene, A method for determining a stochastic transition, *Journal of Mathematical Physics* **20** (1979) 1183–1201. [DOI: 10.1063/1.524170](https://doi.org/10.1063/1.524170)
10. K. R. Meyer, Generic bifurcation of periodic points, *Transactions of the American Mathematical Society* **149** (1970) 95–107. [DOI: 10.1090/S0002-9947-1970-0259289-X](https://doi.org/10.1090/S0002-9947-1970-0259289-X)
11. M. Z. Rafat, M. S. Wheatland and T. R. Bedding, Dynamics of a double pendulum with distributed mass, *American Journal of Physics* **77** (2009) 216–223. [DOI: 10.1119/1.3052072](https://doi.org/10.1119/1.3052072)
12. M. Przybylska and W. Szumiński, Non-integrability of flail triple pendulum, *Chaos, Solitons and Fractals* **53** (2013) 60–74. [DOI: 10.1016/j.chaos.2013.04.008](https://doi.org/10.1016/j.chaos.2013.04.008)
13. J. H. Lowenstein, *Essentials of Hamiltonian Dynamics*, Cambridge University Press (2012). [DOI: 10.1017/CBO9780511793721](https://doi.org/10.1017/CBO9780511793721)
14. A. Martín-Ruiz and E. Chan-López, Dynamics of a Rydberg hydrogen atom near a topologically insulating surface, *Europhysics Letters* **119** (2017) 53001. [DOI: 10.1209/0295-5075/119/53001](https://doi.org/10.1209/0295-5075/119/53001)

The reference pages cite further works where they are used.

## Citation

E. Chan-López, *PoincareSectionTools: Poincaré Sections of Hamiltonian Systems with Two Degrees of Freedom*, Zenodo (2026). [DOI: 10.5281/zenodo.25673730](https://doi.org/10.5281/zenodo.25673730)

This DOI covers all the versions. Each version has its own: [10.5281/zenodo.25857702](https://doi.org/10.5281/zenodo.25857702) for 0.1.2, [10.5281/zenodo.25678080](https://doi.org/10.5281/zenodo.25678080) for 0.1.1 and [10.5281/zenodo.25673731](https://doi.org/10.5281/zenodo.25673731) for 0.1.0. The metadata are in [`CITATION.cff`](CITATION.cff).

The affiliation of the author at the time of each release is recorded in [`AFFILIATIONS.md`](AFFILIATIONS.md).

## Historical background

The interactive function `ClickPoincarePlot2D` has a published antecedent of the same name in the Wolfram Function Repository, contributed by E. Chan-López, Héctor Argote Morales, Wojciech Szumiński and Víctor Castellanos (version 2.0.0, 14 March 2025): <https://resources.wolframcloud.com/FunctionRepository/resources/ClickPoincarePlot2D/>. PoincareSectionTools is an independent development by E. Chan-López.

## License

MIT license, © 2026 Ramón Eduardo Chan López. See [`LICENSE`](LICENSE).
