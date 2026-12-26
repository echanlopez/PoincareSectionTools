<p align="center"><img src="assets/poincaresectiontools_logo.png" alt="PoincareSectionTools" width="100%"></p>

# PoincareSectionTools

Poincaré sections of Hamiltonian systems with two degrees of freedom in Wolfram Language: state reconstruction, return maps, periodic orbits and chaos indicators.

> **In development.** The numerical core is written and tested. Periodic orbits, chaos indicators, the interactive panel and the documentation are not included yet. The paclet is not published in the Wolfram Paclet Repository.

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
ListPlot[orbit["Section"]]
```

## Tests

```text
wolfram -script PacletSource/Tests/RunTests.wl
```

## Requirements and license

Wolfram Language 15.0 or later. MIT license, © 2026 Ramón Eduardo Chan López.

## Historical background

The interactive function `ClickPoincarePlot2D` has a published antecedent of the same name in the Wolfram Function Repository, contributed by E. Chan-López, Héctor Argote Morales, Wojciech Szumiński and Víctor Castellanos (version 2.0.0, 14 March 2025): <https://resources.wolframcloud.com/FunctionRepository/resources/ClickPoincarePlot2D/>. PoincareSectionTools is an independent development by E. Chan-López.
