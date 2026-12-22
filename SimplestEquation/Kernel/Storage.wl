SaveComputation[data_Association, path_String] := Module[{temporary, payload, saved},
 If[FileExistsQ[path], Return[Failure["CheckpointExists", <|"Path" -> path|>], Module]];
 temporary = path <> ".writing-" <> CreateUUID[];
 payload = <|"Format" -> "SimplestEquationCheckpoint", "Version" -> $checkpointFormatVersion,
   "WolframVersion" -> $Version, "Payload" -> data|>;
 saved = Quiet[Check[With[{value = payload}, Export[temporary, HoldComplete[value], "WXF"]], $Failed]];
 If[saved === $Failed, Quiet[DeleteFile[temporary]]; Return[Failure["CheckpointWriteFailed", <|"Path" -> path|>], Module]];
 saved = Quiet[Check[RenameFile[temporary, path], $Failed]];
 If[saved === $Failed,
  Quiet[DeleteFile[temporary]];
  Failure["CheckpointCommitFailed", <|"Path" -> path, "TemporaryPath" -> temporary|>],
  path]
];
LoadComputation[path_String] := Module[{held, payload},
 held = Quiet[Check[Import[path, "WXF"], $Failed]];
 If[!MatchQ[held, HoldComplete[_Association]], Return[Failure["InvalidCheckpoint", <|"Path" -> path|>], Module]];
 payload = ReleaseHold[held];
 If[Lookup[payload, "Format", None] =!= "SimplestEquationCheckpoint" ||
    !MemberQ[{$checkpointFormatVersion, "0.5.1"}, Lookup[payload, "Version", None]] || !AssociationQ[Lookup[payload, "Payload", None]],
   Return[Failure["IncompatibleCheckpoint", <|"Path" -> path|>], Module]];
 payload["Payload"]
];
