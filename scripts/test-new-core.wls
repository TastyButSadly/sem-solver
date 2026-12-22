Module[{root = DirectoryName[DirectoryName[$InputFileName]], report},
 Get[FileNameJoin[{root, "SimplestEquation", "Kernel", "SimplestEquation.wl"}]];
 report = TestReport[FileNames["*.wlt", FileNameJoin[{root, "SimplestEquation", "Tests"}]]];
 Print["New core: ", report["TestsSucceededCount"], " passed; ", report["TestsFailedCount"], " failed."];
 If[report["TestsFailedCount"] > 0, Print[report["TestsFailed"]]];
 If[report["TestsFailedCount"] > 0 || report["TestsSucceededCount"] == 0, Exit[1]];
]
