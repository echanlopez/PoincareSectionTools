(* ::Package:: *)
(* Utilities: failures, predicates, reliability levels, bounded cache and the summary box *)

BeginPackage["EChanLopez`PoincareSectionTools`Utilities`"];

{fail, catchFor, defineMessages, realQ, realVectorQ, rangeQ, phaseVariableQ, optionValues, checkOptions,
 weakest, bounded, summaryBox, $PacletVersion};

Begin["`Private`"];

$PacletVersion = "0.1.0";

(* fail[tag, args] leaves the current computation; the public function that called it issues its own message with
   that tag and returns a Failure *)
fail[tag_String, args_List : {}, data_Association : <||>] := Throw[{tag, args, data}, failure];

SetAttributes[catchFor, HoldRest];
catchFor[head_Symbol, body_] := Catch[body, failure, Function[{value, tag}, report[head, value]]];

report[head_, {tag_, args_, data_}] := With[{template = MessageName[head, tag]},
  Message[MessageName[head, tag], Sequence @@ args];
  Failure[tag, Join[<|"MessageTemplate" -> If[StringQ[template], template, tag], "MessageParameters" -> args|>, data]]];

SetAttributes[defineMessages, HoldFirst];
defineMessages[head_Symbol, rules_List] := Scan[(MessageName[head, #[[1]]] = #[[2]]) &, rules];

realQ[x_] := NumericQ[x] && TrueQ[Im[N[x]] == 0] && ! MatchQ[N[x], _DirectedInfinity | Indeterminate];
realVectorQ[x_, n_] := VectorQ[x, realQ] && Length[x] == n;
rangeQ[{{a_, b_}, {c_, d_}}] := AllTrue[{a, b, c, d}, realQ] && a < b && c < d;
rangeQ[_] := False;

(* a phase variable is written as x[t], with a symbol x and the time variable t *)
phaseVariableQ[_Symbol[t_], t_] := True;
phaseVariableQ[_, _] := False;

optionValues[head_, opts_List] := Association[Join[Options[head], Flatten[opts]]];
checkOptions[head_, opts_List] := With[{bad = Complement[Keys[Flatten[opts]], Keys[Options[head]]]},
  If[bad =!= {}, fail["optx", {First[bad], head}]]];

(* reliability of a result built from several parts: the weakest one *)
$levels = {"Exact", "IntervalEnclosure", "NumericallyValidated", "Estimated", "Undetermined"};
weakest[l_List] := $levels[[Max[1, Lookup[PositionIndex[$levels], l, {5}][[All, 1]]]]];

(* cache with a maximal number of entries; the oldest ones are discarded *)
SetAttributes[bounded, HoldAll];
bounded[cache_Symbol, key_, limit_Integer, value_] := Module[{k = key, v},
  If[! AssociationQ[cache], cache = <||>];
  v = Lookup[cache, Key[k], $missing];
  If[v === $missing,
    v = value;
    If[Length[cache] >= limit, cache = Drop[cache, Ceiling[limit/4]]];
    cache[k] = v];
  v];

(* The usual summary boxes come from an undocumented function of the system, so it is called only here; if it is
   missing or fails, a plain frame is used. *)
summaryBox[head_, expr_, icon_, visible_List, hidden_List, form_] := Module[{b},
  b = Quiet[Check[BoxForm`ArrangeSummaryBox[head, expr, icon,
      Map[BoxForm`SummaryItem[{Row[{#[[1]], ": "}], #[[2]]}] &, visible, {1}],
      Map[BoxForm`SummaryItem[{Row[{#[[1]], ": "}], #[[2]]}] &, hidden, {1}], form], $Failed]];
  If[b === $Failed || Head[b] === BoxForm`ArrangeSummaryBox,
    With[{g = ToBoxes[Framed[Grid[visible, Alignment -> Left]], form]}, InterpretationBox[g, expr]], b]];

End[];
EndPackage[];
