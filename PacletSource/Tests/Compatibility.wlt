(* An orbit is only used with the system it belongs to *)
Get[FileNameJoin[{DirectoryName[$TestFileName], "Systems.wl"}]];
VerificationTest[PoincareReturnMap[hh[0.1073], orbit1] === PoincareReturnMap[orbit1], True, TestID -> "Compatibility-Identical"];
VerificationTest[AssociationQ[PoincareReturnMap[PoincareSystem[{x'[t] == px[t], px'[t] == -x[t] (1 + 2 y[t]), y'[t] == py[t], py'[t] == y[t] (y[t] - 1) - x[t]^2},
     (px[t]^2 + py[t]^2 + x[t]^2 + y[t]^2)/2 + y[t] (x[t]^2 - y[t]^2/3), 1073/10000, t, x[t], {y[t], py[t]}], orbit1]], True, TestID -> "Compatibility-EquivalentExpressions"];
VerificationTest[PoincareReturnMap[hh[1/8], orbit1], Failure["IncompatibleEnergy", _], {PoincareReturnMap::IncompatibleEnergy}, SameTest -> MatchQ, TestID -> "Compatibility-Energy"];
VerificationTest[PoincareReturnMap[osc[1, 0.1073], orbit1], Failure["IncompatibleSystem", _], {PoincareReturnMap::IncompatibleSystem}, SameTest -> MatchQ, TestID -> "Compatibility-System"];
VerificationTest[PoincareReturnMap[hh[0.1073, {px[t], py[t]}], orbit1], Failure["IncompatibleSystem", _], {PoincareReturnMap::IncompatibleSystem}, SameTest -> MatchQ, TestID -> "Compatibility-Projection"];
(* a difference that is too small to be decisive and that is not proved to vanish is neither accepted nor rejected *)
VerificationTest[PoincareReturnMap[PoincareSystem[{x'[t] == px[t], px'[t] == -x[t] - 2 x[t] y[t], y'[t] == py[t], py'[t] == -y[t] - x[t]^2 + y[t]^2},
    (px[t]^2 + py[t]^2 + x[t]^2 + y[t]^2)/2 + x[t]^2 y[t] - y[t]^3/3 + 10^-12 x[t]^2, 0.1073, t, x[t], {y[t], py[t]}], orbit1], Failure["UndecidedSystem", _], {PoincareReturnMap::UndecidedSystem}, SameTest -> MatchQ, TestID -> "Compatibility-Undecided"];
VerificationTest[PoincareReturnMap[{1, 2}], {_Failure, _Failure}, {PoincareReturnMap::orbit, PoincareReturnMap::orbit}, SameTest -> MatchQ, TestID -> "Compatibility-NotAnOrbit"];
