Needs["PacletTools`"];
Module[{root, result},
 root = FileNameJoin[{DirectoryName[DirectoryName[$InputFileName]], "SimplestEquation"}];
 result = PacletTools`PacletBuild[root]; Print[result];
 If[FailureQ[result] || Head[result] =!= Success, Exit[1]];
]
