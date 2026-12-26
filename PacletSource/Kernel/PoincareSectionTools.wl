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

PoincareReconstructionDiagnostics::usage = "PoincareReconstructionDiagnostics[sys, {u, v}] describes the reconstruction of the point {u, v}: roots, transversality, chart, fibre energy, fold and induced form.";
PoincareAdmissibleRegion::usage = "PoincareAdmissibleRegion[sys] finds the points of the projection plane that lift to the energy surface.\nPoincareAdmissibleRegion[sys, {u, v}] decides whether the point {u, v} lifts.";
PoincareDiscriminant::usage = "PoincareDiscriminant[sys] finds and classifies the points of the projection plane where two lifts coincide.";
PoincareInducedSymplecticForm::usage = "PoincareInducedSymplecticForm[sys, {u, v}] gives the symplectic form induced on the section in the coordinates u and v.";
PoincarePeriodicOrbitCandidates::usage = "PoincarePeriodicOrbitCandidates[orbit] finds the close returns of orbit.";
PoincarePeriodicOrbits::usage = "PoincarePeriodicOrbits[orbit] refines the close returns of orbit to periodic orbits.\nPoincarePeriodicOrbits[sys, {{u, v}, k}] looks for a periodic orbit of period k near the point {u, v}.";
PoincareMonodromyMatrix::usage = "PoincareMonodromyMatrix[sys, {u, v}, k] gives the Jacobian matrix of the k-th iterate of the return map at the point {u, v}.";
PoincarePeriodicOrbitStability::usage = "PoincarePeriodicOrbitStability[porbit] classifies the linear stability of the periodic orbit porbit.\nPoincarePeriodicOrbitStability[m, omega] classifies the matrix m that preserves the form omega.";
PoincareMonodromyValidation::usage = "PoincareMonodromyValidation[porbit] compares the monodromy matrix of porbit with an independent computation.";
PoincareChaosIndicators::usage = "PoincareChaosIndicators[orbit] computes the maximal Lyapunov exponent, MEGNO, SALI and GALI of orbit.\nPoincareChaosIndicators[orbit, {ind1, ...}] gives only the indicators indi.";
PoincareLyapunovExponent::usage = "PoincareLyapunovExponent[orbit] estimates the maximal Lyapunov exponent of orbit.";
PoincareMEGNO::usage = "PoincareMEGNO[orbit] computes the mean exponential growth factor of nearby orbits.";
PoincareSALI::usage = "PoincareSALI[orbit] computes the smaller alignment index of orbit.";
PoincareGALI::usage = "PoincareGALI[orbit, k] computes the generalized alignment index of order k of orbit.";
PoincareRecurrenceStatistics::usage = "PoincareRecurrenceStatistics[orbit] gives the recurrence rate and the return times of orbit.";
PoincareRotationNumber::usage = "PoincareRotationNumber[orbit] gives the mean rotation of the return map around the centroid of orbit.\nPoincareRotationNumber[orbit, {u, v}] uses the centre {u, v}.";
PoincareBoxCountingDimension::usage = "PoincareBoxCountingDimension[orbit] estimates the box-counting dimension of the section of orbit.";
PoincareFillFraction::usage = "PoincareFillFraction[orbit] gives the fraction of the admissible region that orbit visits.";
PoincareEnergyContinuation::usage = "PoincareEnergyContinuation[porbit] follows the periodic orbit porbit in the energy.\nPoincareEnergyContinuation[porbit, {e1, ...}] uses the energies ei.";
PoincareOrbitRevalidation::usage = "PoincareOrbitRevalidation[orbit] integrates orbit again with stricter settings and compares the results.";

PoincareSectionPlot::usage = "PoincareSectionPlot[orbit] draws the section of orbit, of a list of orbits or of a project.\nPoincareSectionPlot[orbit, porbits] adds the periodic orbits porbits.";
PoincareReturnMapPlot::usage = "PoincareReturnMapPlot[orbit] draws the iterates of the return map, coloured by their order.";
PoincareDiscriminantPlot::usage = "PoincareDiscriminantPlot[sys] draws the discriminant of sys. The result of PoincareDiscriminant can be given instead.";
PoincareChaosPlot::usage = "PoincareChaosPlot[indicators] draws the chaos indicators against time.\nPoincareChaosPlot[indicators, ind] draws only the indicator ind.";
PoincareEnergyContinuationPlot::usage = "PoincareEnergyContinuationPlot[continuation] draws the trace of the monodromy matrix against the energy.";
PoincareOrbitReport::usage = "PoincareOrbitReport[orbit] shows what is known about orbit on one page.\nPoincareOrbitReport[orbit, {res1, ...}] includes the results resi.";
PoincareProject::usage = "PoincareProject[sys] creates a project for the system sys.\nPoincareProject[sys, orbits] creates a project with orbits.";
PoincareProjectSave::usage = "PoincareProjectSave[project] saves project in its folder.\nPoincareProjectSave[project, loc] saves it in the folder loc, or in one file if loc ends in .wxf.";
PoincareProjectOpen::usage = "PoincareProjectOpen[loc] opens the project saved in loc. Nothing is integrated.";
ClickPoincarePlot2D::usage = "ClickPoincarePlot2D[sys, tmax] opens a panel in which each click starts an orbit of sys, integrated up to time tmax.\nClickPoincarePlot2D[project] opens a panel with the orbits of project.\nClickPoincarePlot2D[odes, h, energy, t, tmax, cross, {u, v}] creates the system and opens the panel.";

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
     FileNameJoin[{"Core", "OrbitData.wl"}],
     FileNameJoin[{"Geometry", "AdmissibleRegion.wl"}],
     FileNameJoin[{"Geometry", "Discriminant.wl"}],
     FileNameJoin[{"Geometry", "Diagnostics.wl"}],
     FileNameJoin[{"PeriodicOrbits", "Stability.wl"}],
     FileNameJoin[{"PeriodicOrbits", "Candidates.wl"}],
     FileNameJoin[{"PeriodicOrbits", "Monodromy.wl"}],
     FileNameJoin[{"Chaos", "Indicators.wl"}],
     FileNameJoin[{"Analysis", "Recurrence.wl"}],
     FileNameJoin[{"Analysis", "Continuation.wl"}],
     FileNameJoin[{"Analysis", "Revalidation.wl"}],
     FileNameJoin[{"Persistence", "Format.wl"}],
     FileNameJoin[{"Persistence", "Journal.wl"}],
     FileNameJoin[{"Persistence", "Project.wl"}],
     FileNameJoin[{"Visualization", "Plots.wl"}],
     FileNameJoin[{"Visualization", "OrbitReport.wl"}],
     FileNameJoin[{"Interface", "Store.wl"}],
     FileNameJoin[{"Interface", "Panel.wl"}],
     FileNameJoin[{"Interface", "Session.wl"}]}]
];

EndPackage[];
