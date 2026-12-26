(* ::Package:: *)
(* Format: files of a project. A file is a WXF envelope with the name and version of the format, the SHA-256 of the
   content and the serialized content. A file is written once and never changed: it is written with a temporary name,
   read back, and renamed to a name that did not exist. *)

BeginPackage["EChanLopez`PoincareSectionTools`Persistence`Format`", {"EChanLopez`PoincareSectionTools`Utilities`"}];

{writeFile, readFile, writeBytes, encode, decode, safeQ, $FormatVersion, migrate, $migrations, checksum};

Begin["`Private`"];

$FormatVersion = {1, 0};
checksum[b_ByteArray] := Hash[b, "SHA256", "HexString"];

encode[format_, data_] := With[{b = BinarySerialize[data]}, If[! With[{d = data}, safeQ[HoldComplete[d]]], fail["NotSerializable"]];
   BinarySerialize[<|"Format" -> "PoincareSectionTools/" <> format, "FormatVersion" -> $FormatVersion, "Checksum" -> checksum[b], "Payload" -> b|>]];

(* A project can come from another person, so nothing in it is evaluated before it has been checked. Only data and
   mathematical functions of the system are accepted. *)
$allowed = Hold[HoldComplete, List, Association, Rule, RuleDelayed, True, False, None, Automatic, Null, All, Infinity, DirectedInfinity, Indeterminate, Missing, MachinePrecision, Rational, Complex, Real, Integer, String,
   And, Or, Not, Less, LessEqual, Greater, GreaterEqual, Equal, Unequal, Inequality, Piecewise, Pi, E, Degree, GoldenRatio, EulerGamma, Catalan, Boole,
   MaxStepSize, AccuracyGoal, PrecisionGoal, WorkingPrecision, Method, RGBColor, ByteArray, I];
$allowedNames = Union[Flatten[List @@ Map[Function[s, SymbolName[Unevaluated[s]], HoldFirst], $allowed]]];
allowedQ[name_, context_] := context === "System`" && (MemberQ[$allowedNames, name] || StringStartsQ[name, "\[FormalA]" | "\[FormalU]" | "\[FormalV]" | "\[FormalW]" | "\[FormalZ]"] || MemberQ[Attributes[Evaluate["System`" <> name]], NumericFunction]);
allowedQ[name_] := allowedQ[name] = allowedQ[name, "System`"];
safeQ[held_HoldComplete] := Module[{h = held /. a_List?Developer`PackedArrayQ :> 0, s},
  s = DeleteDuplicates[Cases[h, x_Symbol :> {SymbolName[Unevaluated[x]], Context[Unevaluated[x]]}, {1, Infinity}, Heads -> True]];
  AllTrue[s, #[[2]] === "System`" && allowedQ[#[[1]]] &]];

(* the content, or a string with the reason why it cannot be used *)
decode[format_, bytes_] := Module[{env, held, v},
  If[! ByteArrayQ[bytes], Return["Damaged"]];
  env = Quiet[Check[BinaryDeserialize[bytes, HoldComplete], $Failed]];
  If[! MatchQ[env, HoldComplete[KeyValuePattern[{"Format" -> _String, "FormatVersion" -> {_Integer, _Integer}, "Checksum" -> _String, "Payload" -> _ByteArray}]]], Return["Damaged"]];
  env = First[env];
  If[env["Format"] =!= "PoincareSectionTools/" <> format, Return["WrongFormat"]];
  If[env["FormatVersion"][[1]] > $FormatVersion[[1]], Return["NewerFormat"]];
  If[checksum[env["Payload"]] =!= env["Checksum"], Return["Damaged"]];
  held = Quiet[Check[BinaryDeserialize[env["Payload"], HoldComplete], $Failed]];
  Which[! MatchQ[held, _HoldComplete], "Damaged", ! safeQ[held], "Unsafe", True, migrate[format, env["FormatVersion"], First[held]]]];

(* ---- older formats ---- one function for each change of the major version, applied one after another in memory *)
$migrations = <||>;
migrate[format_, {major_, _}, data_] := Module[{d = data, m = major},
  While[m < $FormatVersion[[1]], If[! KeyExistsQ[$migrations, {format, m}], Return["OldFormat", Module]]; d = $migrations[{format, m}][d]; m++];
  d];

(* ---- files ---- True, or a string with the reason *)
writeBytes[path_, bytes_] := Module[{tmp = path <> "." <> ToString[$ProcessID] <> ".tmp", ok, s},
  If[FileExistsQ[path], Return["Exists"]];
  If[! DirectoryQ[DirectoryName[path]] && Quiet[CreateDirectory[DirectoryName[path]]] === $Failed, Return["NotWritable"]];
  s = Quiet[OpenWrite[tmp, BinaryFormat -> True]];
  If[Head[s] =!= OutputStream, Return["NotWritable"]];
  ok = Quiet[Check[BinaryWrite[s, bytes]; True, False]]; Close[s];
  If[! (TrueQ[ok] && Quiet[ReadByteArray[tmp]] === bytes), Quiet[DeleteFile[tmp]]; Return["NotWritable"]];
  If[Quiet[Check[RenameFile[tmp, path], $Failed]] === $Failed, Quiet[DeleteFile[tmp]]; "NotWritable", True]];
writeFile[path_, format_, data_] := writeBytes[path, encode[format, data]];
readFile[path_, format_] := If[FileExistsQ[path], decode[format, Quiet[ReadByteArray[path]]], "Absent"];

End[];
EndPackage[];
