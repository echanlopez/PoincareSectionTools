(* ::Package:: *)
(* Journal: operations appended to a file. A record is its length (4 bytes), its CRC-32 (4 bytes) and its content. An
   interrupted write leaves an incomplete last record, which is recognised and ignored. *)

BeginPackage["EChanLopez`PoincareSectionTools`Persistence`Journal`", {"EChanLopez`PoincareSectionTools`Utilities`", "EChanLopez`PoincareSectionTools`Persistence`Format`"}];

{appendRecord, readRecords, recordBytes};

Begin["`Private`"];

recordBytes[data_] := With[{b = BinarySerialize[data]}, Join[ByteArray[IntegerDigits[Length[b], 256, 4]], ByteArray[IntegerDigits[Hash[b, "CRC32"], 256, 4]], b]];

appendRecord[path_, data_] := Module[{s, ok},
  s = Quiet[OpenAppend[path, BinaryFormat -> True]];
  If[Head[s] =!= OutputStream, Return[False]];
  ok = Quiet[Check[BinaryWrite[s, recordBytes[data]]; True, False]]; Close[s]; ok];

(* {records, complete}: complete is False if the file has something after the last valid record *)
readRecords[path_] := Module[{b, n, i = 1, len, out = {}, r, held},
  If[! FileExistsQ[path], Return[{{}, True}]];
  b = Quiet[ReadByteArray[path]];
  If[! ByteArrayQ[b], Return[{{}, b === EndOfFile || b === {}}]];
  n = Length[b];
  While[i + 7 <= n,
    len = FromDigits[Normal[b[[i ;; i + 3]]], 256];
    If[len < 1 || i + 7 + len > n, Break[]];
    r = b[[i + 8 ;; i + 7 + len]];
    If[Hash[r, "CRC32"] =!= FromDigits[Normal[b[[i + 4 ;; i + 7]]], 256], Break[]];
    held = Quiet[Check[BinaryDeserialize[r, HoldComplete], $Failed]];
    If[! MatchQ[held, _HoldComplete] || ! safeQ[held], Break[]];
    AppendTo[out, First[held]]; i = i + 8 + len];
  {out, i == n + 1}];

End[];
EndPackage[];
