(* ::Package:: *)
(* System: specification of a Hamiltonian system with a coordinate section. The phase variables are stored as the
   formal variables z[1], ..., z[4], in the order of the equations, so a stored system does not depend on the
   names used by its author. *)

BeginPackage["EChanLopez`PoincareSectionTools`Core`System`",
  {"EChanLopez`PoincareSectionTools`", "EChanLopez`PoincareSectionTools`Utilities`"}];

{zs, systemQ, systemData, runtime, conditionQ, recOption, withReconstructionOptions, systemRelation,
 requireCompatible, systemFromData, atEnergy, fieldJacobian, $SystemSchema, coordinateLabels};

Begin["`Private`"];

$SystemSchema = 1;
zs = Array[\[FormalZ], 4];

$reconstructionDefaults = <|"LiftDomain" -> Automatic, "TangencyTolerance" -> 10^-8, "ChartTolerance" -> 10^-6,
   "DiscriminantTolerance" -> 10^-3, "RequireCertifiedUniqueness" -> False, "IntervalDepth" -> 40|>;

Options[PoincareSystem] = {"SectionCondition" -> True, "ProjectionRange" -> Automatic, "ReconstructionOptions" -> {}};

defineMessages[PoincareSystem, {
  "odes" -> "`1` must be a list of four first-order autonomous differential equations, one for each phase variable.",
  "vars" -> "The section variable `1` and the projection variables `2` must be three different phase variables of the system, written as x[`3`].",
  "ham" -> "The Hamiltonian `1` does not give a real number on the phase variables.",
  "nocons" -> "The Hamiltonian is not conserved by the equations, so the energy does not determine the missing variable.",
  "energy" -> "The energy `1` must be a real number.",
  "cond" -> "The value of the option \"SectionCondition\" must be True or a condition on the phase variables; `1` was given.",
  "range" -> "The projection range `1` must be Automatic or {{umin, umax}, {vmin, vmax}} with umin < umax and vmin < vmax.",
  "recopt" -> "The value of the option \"ReconstructionOptions\" must be a list of rules with keys among `2`; `1` was given.",
  "optx" -> "Unknown option `1` for `2`.",
  "prop" -> "`1` is not a property of the system.",
  "invalid" -> "The data do not describe a valid system."}];

PoincareSystem[odes_List, h_, energy_, t_Symbol, cross_, recover : {_, _}, opts : OptionsPattern[]] :=
  catchFor[PoincareSystem, checkOptions[PoincareSystem, {opts}];
   buildSystem[odes, h, energy, t, cross, recover, optionValues[PoincareSystem, {opts}]]];

(* a local change of the range gives a new object with the same mathematical identity *)
PoincareSystem[sys_PoincareSystem?systemQ, "ProjectionRange" -> r_] := catchFor[PoincareSystem,
   If[r =!= Automatic && ! rangeQ[r], fail["range", {r}]];
   PoincareSystem[$SystemSchema, KeyTake[Append[systemData[sys], "ProjectionRange" -> r], $required]]];

buildSystem[odes_, h_, energy_, t_, cross_, recover_, o_] := Module[
  {heads, rules, rhs, ham, ic, iu, iv, cond, rec, pairs},
  If[! (Length[odes] == 4 && AllTrue[odes, MatchQ[#, Derivative[1][_Symbol][t] == _] &]), fail["odes", {Short[odes]}]];
  heads = odes[[All, 1, 0, 1]];
  If[! DuplicateFreeQ[heads], fail["odes", {Short[odes]}]];
  rules = Thread[Map[#[t] &, heads] -> zs];
  rhs = odes[[All, 2]] /. rules;
  If[! FreeQ[rhs, t] || ! FreeQ[rhs, Alternatives @@ heads], fail["odes", {Short[odes]}]];
  If[! AllTrue[Join[{cross}, recover], phaseVariableQ[#, t] &], fail["vars", {cross, recover, t}]];
  {ic, iu, iv} = Map[FirstPosition[heads, Head[#], {0}, {1}][[1]] &, Join[{cross}, recover]];
  If[MemberQ[{ic, iu, iv}, 0] || ! DuplicateFreeQ[{ic, iu, iv}], fail["vars", {cross, recover, t}]];
  If[! realQ[energy], fail["energy", {energy}]];
  (* the Hamiltonian is a function of the list of phase variables, or an expression in them *)
  ham = If[FreeQ[h, Alternatives @@ Keys[rules]], h[zs], h /. rules];
  cond = o["SectionCondition"] /. Join[rules, Thread[heads -> zs]];
  rec = checkReconstruction[o["ReconstructionOptions"]];
  If[o["ProjectionRange"] =!= Automatic && ! rangeQ[o["ProjectionRange"]], fail["range", {o["ProjectionRange"]}]];
  checkHamiltonian[rhs, ham, h];
  If[! (cond === True || AnyTrue[$samples, BooleanQ[Quiet[cond /. Thread[zs -> #]]] &]), fail["cond", {o["SectionCondition"]}]];
  pairs = canonicalPairs[rhs, ham];
  assemble[<|"VectorField" -> rhs, "Hamiltonian" -> ham, "Variables" -> Map[SymbolName, heads], "Time" -> SymbolName[t],
    "Energy" -> energy, "Section" -> <|"Index" -> ic, "Value" -> 0|>, "Projection" -> {iu, iv},
    "LiftIndex" -> First[Complement[Range[4], {ic, iu, iv}]], "SectionCondition" -> cond,
    "CanonicalPairs" -> pairs[[1]], "CanonicalPairsReliability" -> pairs[[2]],
    "ProjectionRange" -> o["ProjectionRange"], "ReconstructionOptions" -> rec|>]];

(* identity of the mathematical problem: names, range and tolerances are not part of it *)
identity[d_] := Hash[BinarySerialize[{"PoincareSystem", d["VectorField"], d["Hamiltonian"], d["Energy"],
     d["Section"]["Index"], d["Section"]["Value"], d["Projection"], d["SectionCondition"],
     Lookup[d["ReconstructionOptions"], "LiftDomain", Automatic]}], "SHA256", "HexString"];
assemble[d_] := PoincareSystem[$SystemSchema, KeyTake[Join[<|"ID" -> identity[d]|>, d], $required]];

checkReconstruction[r_] := Module[{a = Quiet[Association[r]]},
  If[! (AssociationQ[a] && SubsetQ[Keys[$reconstructionDefaults], Keys[a]] && domainQ[Lookup[a, "LiftDomain", Automatic]]),
    fail["recopt", {r, Keys[$reconstructionDefaults]}]];
  KeySort[a]];
domainQ[Automatic | All | {-Infinity, Infinity}] := True;
domainQ[{a_, b_}] := (a === -Infinity || realQ[a]) && (b === Infinity || realQ[b]) && TrueQ[a < b];
domainQ[_] := False;

(* sample points, fixed so that the checks are reproducible *)
$samples = Join[
   {{0.1234, 0.2345, 0.0987, 0.0765}, {-0.0571, 0.0833, 0.1419, -0.1137}, {0.0311, -0.1222, -0.0654, 0.0912}},
   Table[Mod[k {0.8566748838545029, 0.7338918566271260, 0.6287067210378087, 0.5385972572236101}, 1] 2.4 - 1.2, {k, 12}]];

checkHamiltonian[rhs_, ham_, h_] := Module[{val, rate, scale},
  val = Select[$samples, realQ[Quiet[ham /. Thread[zs -> #]]] && realVectorQ[Quiet[rhs /. Thread[zs -> #]], 4] &];
  If[val === {}, fail["ham", {h}]];
  rate = D[ham, {zs}] . rhs;
  If[TrueQ[Quiet[TimeConstrained[Simplify[rate], 2, $Failed]] === 0], Return[Null]];
  scale[p_] := 1 + Norm[Quiet[N[D[ham, {zs}] /. Thread[zs -> p]]]] Norm[Quiet[N[rhs /. Thread[zs -> p]]]];
  If[AnyTrue[val, With[{r = Quiet[N[rate /. Thread[zs -> #]]]}, NumberQ[r] && Abs[r] > 10^-8 scale[#]] &], fail["nocons"]]];

(* pairs {q, p} with q' = dH/dp and p' = -dH/dq: found on the samples and then proved symbolically if possible *)
canonicalPairs[rhs_, ham_] := Module[{grad = D[ham, {zs}], all, dif, num, ok},
  all = Flatten[Map[Tuples[Map[{#, Reverse[#]} &, #]] &, {{{1, 2}, {3, 4}}, {{1, 3}, {2, 4}}, {{1, 4}, {2, 3}}}], 1];
  dif[m_] := Flatten[Map[{rhs[[#[[1]]]] - grad[[#[[2]]]], rhs[[#[[2]]]] + grad[[#[[1]]]]} &, m]];
  num[m_] := With[{v = Select[Map[Quiet[N[dif[m] /. Thread[zs -> #]]] &, $samples], VectorQ[#, NumberQ] &]}, v =!= {} && Max[Abs[v]] < 10^-8];
  ok = SelectFirst[all, num, None];
  If[ok === None, Return[{Missing["NotHamiltonian"], "NumericallyValidated"}]];
  {ok, If[TrueQ[Quiet[TimeConstrained[Simplify[dif[ok]], 5, $Failed]] === {0, 0, 0, 0}], "Exact", "NumericallyValidated"]}];

(* ---- the object ---- *)
systemQ[PoincareSystem[_Integer, d_Association]] := KeyExistsQ[d, "ID"] && KeyExistsQ[d, "VectorField"];
systemQ[_] := False;
systemData[PoincareSystem[_Integer, d_Association]] := d;

$derived = {"SymplecticMatrix", "AreaPreservingProjection", "SectionDerivative"};
PoincareSystem[s_Integer, d_Association]["Properties"] := Sort[Join[Keys[d], $derived, {"Properties"}]];
(sys : PoincareSystem[_Integer, d_Association])[p_String] := Which[
   KeyExistsQ[d, p], d[p],
   p === "SymplecticMatrix", runtime[sys]["J"],
   p === "SectionDerivative", d["VectorField"][[d["Section"]["Index"]]],
   p === "AreaPreservingProjection", If[ListQ[d["CanonicalPairs"]], MemberQ[Map[Sort, d["CanonicalPairs"]], Sort[d["Projection"]]], Missing["NotHamiltonian"]],
   True, Message[PoincareSystem::prop, p]; Missing["UnknownProperty", p]];

PoincareSystem /: Normal[PoincareSystem[s_Integer, d_Association]] := Join[<|"Type" -> "PoincareSystem", "SchemaVersion" -> s|>, d];
PoincareSystem[a_Association] := catchFor[PoincareSystem, systemFromData[a]];

$required = {"ID", "VectorField", "Hamiltonian", "Variables", "Time", "Energy", "Section", "Projection", "LiftIndex",
   "SectionCondition", "CanonicalPairs", "CanonicalPairsReliability", "ProjectionRange", "ReconstructionOptions"};
systemFromData[a_Association] := Module[{d = KeyDrop[a, {"Type", "SchemaVersion"}]},
  If[! (Lookup[a, "SchemaVersion", 0] === $SystemSchema && Sort[Keys[d]] === Sort[$required] &&
       Length[d["VectorField"]] == 4 && realQ[d["Energy"]] && identity[d] === d["ID"]), fail["invalid"]];
  PoincareSystem[$SystemSchema, KeyTake[d, $required]]];

(* ---- numerical functions of a system, built once ---- *)
$runtime = <||>;
runtime[sys_] := bounded[$runtime, sys["ID"], 64, compile[systemData[sys]]];
(* the same system at another energy, and the Jacobian matrix of the field *)
atEnergy[sys_, e_] := assemble[KeyDrop[Append[systemData[sys], "Energy" -> e], "ID"]];
fieldJacobian[sys_] := D[sys["VectorField"], {zs}];
asFunction[e_] := With[{b = e /. Thread[zs -> Array[Slot, 4]]}, Function[b]];
compile[d_] := With[{f = d["VectorField"], g = D[d["Hamiltonian"], {zs}], pr = d["CanonicalPairs"]},
  <|"Field" -> asFunction[f], "Gradient" -> asFunction[g], "Hamiltonian" -> asFunction[d["Hamiltonian"]],
    "Rate" -> asFunction[f[[d["Section"]["Index"]]]], "Condition" -> asFunction[d["SectionCondition"]],
    "J" -> If[ListQ[pr], Normal[SparseArray[Flatten[Map[{# -> 1, Reverse[#] -> -1} &, pr]], {4, 4}]], Missing["NotHamiltonian"]]|>];

conditionQ[sys_, s_] := If[sys["SectionCondition"] === True, True, TrueQ[runtime[sys]["Condition"] @@ s]];
recOption[sys_, name_] := Lookup[sys["ReconstructionOptions"], name, $reconstructionDefaults[name]];

(* reconstruction options given to a single call; the lift domain changes the problem, so the identity is computed
   again *)
withReconstructionOptions[sys_, Automatic | {}] := sys;
withReconstructionOptions[sys_, r_] := assemble[KeyDrop[Append[systemData[sys],
     "ReconstructionOptions" -> KeySort[Join[sys["ReconstructionOptions"], checkReconstruction[r]]]], "ID"]];

coordinateLabels[sys_, i_List] := sys["Variables"][[i]];

(* ---- compatibility of two systems ---- *)
systemRelation[a_, b_] := Module[{da = systemData[a], db = systemData[b], same, dif, zero},
  If[da["ID"] === db["ID"], Return["Identical"]];
  same = AllTrue[{"Section", "Projection", "SectionCondition"}, da[#] === db[#] &] &&
    Lookup[da["ReconstructionOptions"], "LiftDomain", Automatic] === Lookup[db["ReconstructionOptions"], "LiftDomain", Automatic];
  If[! same, Return["Incompatible"]];
  dif = Append[da["VectorField"] - db["VectorField"], da["Hamiltonian"] - db["Hamiltonian"]];
  (* a clear numerical difference decides at once; equality has to be proved *)
  If[AnyTrue[$samples, With[{v = Quiet[N[dif /. Thread[zs -> #]]]}, VectorQ[v, NumberQ] && Max[Abs[v]] > 10^-6] &], Return["Incompatible"]];
  zero = Quiet[TimeConstrained[Simplify[Rationalize[dif, 0]], 5, $Failed]];
  If[zero =!= {0, 0, 0, 0, 0}, Return["Undecided"]];
  If[TrueQ[Quiet[Rationalize[da["Energy"], 0] == Rationalize[db["Energy"], 0]]], "Equivalent", "DifferentEnergy"]];

requireCompatible[sys_, other_] := Switch[systemRelation[sys, other],
  "Identical" | "Equivalent", Null,
  "DifferentEnergy", fail["IncompatibleEnergy", {sys["Energy"], other["Energy"]}],
  "Undecided", fail["UndecidedSystem"],
  _, fail["IncompatibleSystem"]];

(* ---- display ---- *)
PoincareSystem /: MakeBoxes[sys : PoincareSystem[_Integer, d_Association], form : (StandardForm | TraditionalForm)] /; systemQ[sys] :=
  summaryBox[PoincareSystem, sys, None,
   {{"Variables", Row[d["Variables"], ", "]}, {"Energy", d["Energy"]}, {"Section", Row[{d["Variables"][[d["Section"]["Index"]]], " = 0"}]}, {"Projection", Row[{"(", Row[coordinateLabels[sys, d["Projection"]], ", "], ")"}]}},
   {{"Canonical pairs", If[ListQ[d["CanonicalPairs"]], Row[Map[Row[{"(", Row[d["Variables"][[#]], ", "], ")"}] &, d["CanonicalPairs"]], " "], "none"]}, {"Identifier", StringTake[d["ID"], 12]}}, form];

End[];
EndPackage[];
