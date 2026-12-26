(* ::Package:: *)
(* PoincareSectionTools. Copyright (c) 2026 Ramon Eduardo Chan Lopez (E. Chan-Lopez). MIT License. *)

BeginPackage["EChanLopez`PoincareSectionTools`"];

PoincareSystem::usage = "PoincareSystem[odes, h, energy, t, cross, {u, v}] represents the Hamiltonian system odes with Hamiltonian h at the given energy, with the section cross = 0 and the projection variables u and v.";
PoincareInitialState::usage = "PoincareInitialState[sys, {u, v}] reconstructs the states of the section that project onto the point {u, v}.";
PoincareOrbit::usage = "PoincareOrbit[sys, {u, v}, tmax] integrates the orbit that starts at the point {u, v} of the section up to time tmax.";
PoincareOrbits::usage = "PoincareOrbits[sys, {{u1, v1}, ...}, tmax] integrates the orbits that start at the points {ui, vi}.";
ExtendPoincareOrbit::usage = "ExtendPoincareOrbit[orbit, dt] continues the integration of orbit for another dt units of time.";
PoincareReturnMap::usage = "PoincareReturnMap[orbit] gives the iterates of the return map stored in orbit.";
PoincareOrbitData::usage = "PoincareOrbitData[...] represents an orbit with its crossings of the section.";

(* The modules are loaded from the bottom layer to the top one. Each module names the modules that it uses in its
   BeginPackage, so a dependency in the opposite direction cannot be written by accident. The Block keeps the
   contexts of the modules out of the context path of the user. *)
Block[{$ContextPath = $ContextPath},
  Scan[
    Get[FileNameJoin[{DirectoryName[$InputFileName], #}]] &,
    {"Utilities.wl",
     FileNameJoin[{"Core", "System.wl"}],
     FileNameJoin[{"Core", "Fibre.wl"}],
     FileNameJoin[{"Core", "Reconstruction.wl"}],
     FileNameJoin[{"Core", "Integration.wl"}],
     FileNameJoin[{"Core", "OrbitData.wl"}]}]
];

EndPackage[];
