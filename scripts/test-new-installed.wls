Module[{root, archive, installed, report, source,files},
 root = DirectoryName[DirectoryName[$InputFileName]];
 archive = FileNames["SimplestEquation-*.paclet", FileNameJoin[{root, "SimplestEquation", "build"}]];
 If[Length[archive] != 1, Print["Expected one built paclet: ", archive]; Exit[1]];
 archive = First[archive];
 installed = PacletInstall[archive, ForceVersionInstall -> True];
 If[FailureQ[installed], Print[installed]; Exit[1]];
 SetDirectory[$TemporaryDirectory]; Needs["SimplestEquation`"];
 source = FindFile["SimplestEquation`"];
 Print["Installed kernel: ", source];
 If[StringStartsQ[source, FileNameJoin[{root, "SimplestEquation", "Kernel"}]], Exit[1]];
 files=FileNames["*.wl",FileNameJoin[{root,"SimplestEquation","Kernel"}]];
 If[!AllTrue[files,FileHash[#,"SHA256"]===FileHash[FileNameJoin[{DirectoryName[source],FileNameTake[#]}],"SHA256"]&],
  Print["Installed kernel files differ from the workspace."];Exit[1]];
 report = TestReport[FileNames["*.wlt", FileNameJoin[{root, "SimplestEquation", "Tests"}]]];
 Print["Installed core: ", report["TestsSucceededCount"], " passed; ", report["TestsFailedCount"], " failed."];
 If[report["TestsFailedCount"] > 0, Print[report["TestsFailed"]]];
 If[report["TestsFailedCount"] > 0 || report["TestsSucceededCount"] == 0, Exit[1]];
]
