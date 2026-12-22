Module[{dir, root, cases, selected, budget, limit, strategy, strategies, reconstruct, output,
  runCase, checkControl, records, summary, failed, wallSeconds},
  dir = DirectoryName[$InputFileName];
  root = DirectoryName[DirectoryName[dir]];
  If[Get[FileNameJoin[{root, "SimplestEquation", "Kernel", "SimplestEquation.wl"}]] === $Failed ||
    Get[FileNameJoin[{dir, "Cases.wl"}]] === $Failed, Exit[1]];
  $HistoryLength = 0;

  cases = KudryashovSEMBenchmark`BenchmarkCases[];
  selected = Replace[Environment["SEM_KUDRYASHOV_CASE"], $Failed -> "all"];
  cases = Switch[selected,
    "all", cases,
    "symbolic", Select[cases, #["Control"] === None &],
    "controls", Select[cases, AssociationQ[#["Control"]] &],
    _, Select[cases, #["ID"] === selected ||
      (#["Control"] === None && "ode-" <> ToString[#["ODE"]] === selected) &]];
  budget = Replace[Environment["SEM_KUDRYASHOV_LIMIT"], $Failed -> "180"];
  strategy = Replace[Environment["SEM_KUDRYASHOV_STRATEGY"], $Failed -> "AlgebraicFirst"];
  strategies = If[strategy === "both", {"AlgebraicFirst", "Direct"}, {strategy}];
  reconstruct = Replace[Environment["SEM_KUDRYASHOV_RECONSTRUCT"], $Failed -> "1"];
  If[cases === {} || !StringMatchQ[budget, DigitCharacter ..] || FromDigits[budget] <= 0 ||
    !SubsetQ[{"AlgebraicFirst", "Direct"}, strategies] || !MemberQ[{"0", "1"}, reconstruct],
    Print["Invalid case, time limit, strategy, or reconstruction mode."]; Exit[2]];
  limit = FromDigits[budget];
  reconstruct = reconstruct === "1";
  output = CreateDirectory[FileNameJoin[{root, "tmp", CreateUUID["kudryashov-2026-"]}],
    CreateIntermediateDirectories -> True];
  Print["Results: ", output];

  checkControl[problem_, control_, analyses_] := Module[{condition, rules, wrong, check},
    condition = Or @@ Lookup[Select[analyses, #["Kind"] === "CoefficientIdentity" &], "Condition"];
    rules = control["Rules"];
    wrong = ReplacePart[rules, -1 -> (rules[[-1, 1]] -> rules[[-1, 2]] + 1)];
    check = SimplestEquation`VerifySolution[
      Join[problem, <|"Relation" -> (problem["Relation"] /. rules), "Coefficients" -> {}|>], control["Profile"], True,
      "DomainCertificate" -> False];
    <|"ExactProfileVerified" -> TrueQ[Lookup[check, "Checks", {}] === {True, True}],
      "AcceptsExactCoefficients" -> TrueQ[Simplify[condition /. rules]],
      "RejectsPerturbedCoefficients" -> TrueQ[Simplify[condition /. wrong] === False]|>
  ];

  runCase[case_, method_, allocation_] := Module[{problem, elapsed, result, analyses, control, record, saved,
    families, variable, nonconstant, verified = {}, lastStage = Null, progress},
    problem = case["Problem"];
    Print[case["ID"], " ", method, " / allocated ", allocation, " s"];
    ClearSystemCache[];
    progress[event_] := (
      lastStage = event["Stage"];
      If[lastStage === "FamilyVerified", AppendTo[verified, event["Details"]]]);
    {elapsed, result} = AbsoluteTiming[Which[
      FailureQ[problem], problem,
      allocation <= 0, $TimedOut,
      True, TimeConstrained[SimplestEquation`SolveProblem[problem,
        (* Leave time for SolveProblem to assemble partial results after an internal timeout. *)
        "TimeLimit" -> Max[0.001, allocation - Min[2, allocation/10]],
        "Reconstruct" -> reconstruct, "PoleAnalysis" -> False, "CoefficientStrategy" -> method,
        "ProgressFunction" -> progress],
        allocation, $TimedOut]]];
    analyses = If[AssociationQ[result], result["Analyses"], {}];
    families = If[AssociationQ[result], result["Families"], DeleteDuplicates[verified]];
    variable = If[AssociationQ[problem], problem["Variable"], None];
    nonconstant = Count[families, family_ /; family["Checks"] === {True, True} &&
      !FreeQ[family["Formula"], variable] && Lookup[family, "OutputConstantCondition", False] =!= True];
    control = Which[
      case["Control"] === None, Null,
      AssociationQ[result] && result["CoefficientClassification"]["Status"] === "CompleteForSelectedAnsatz",
        checkControl[problem, case["Control"], analyses],
      True, "Unfinished"];
    record = Join[KeyDrop[case, {"Problem", "Control"}], <|
      "Strategy" -> method, "Seconds" -> elapsed, "AllocatedSeconds" -> allocation,
      "Status" -> Which[AssociationQ[result], result["Status"], result === $TimedOut, "HardTimeout", True, "Failed"],
      "CoefficientClassification" -> If[AssociationQ[result], result["CoefficientClassification"]["Status"], "Unfinished"],
      "ReconstructionCoverage" -> If[AssociationQ[result], result["Reconstruction"]["Coverage"], "Incomplete"],
      "Unresolved" -> If[AssociationQ[result], Length[result["Unresolved"]], Null],
      "LastProgressStage" -> lastStage,
      "UnresolvedStages" -> If[AssociationQ[result], Lookup[#, "Stage", Lookup[#, "Operation", "CoefficientReduction"]] & /@
        result["Unresolved"], {}],
      "FamilyStatuses" -> Counts[Lookup[families, "Status", {}]], "ZDependentFormulasWithZeroResiduals" -> nonconstant,
      "Charts" -> Map[Function[analysis, <|
        "Chart" -> analysis["Chart"]["ID"], "Component" -> Lookup[analysis["Chart"], "Component", Null],
        "Equations" -> If[KeyExistsQ[analysis, "Equations"], Length[analysis["Equations"]], Null],
        "Status" -> Lookup[analysis, "CoefficientClassification", "Unfinished"],
        "Timings" -> Lookup[analysis, "Timings", <||>]|>], analyses],
      "Control" -> control|>];
    saved = SimplestEquation`SaveComputation[<|"Case" -> case, "Result" -> result, "Summary" -> record,
      "FamiliesBeforeHardTimeout" -> If[result === $TimedOut, families, {}]|>,
      FileNameJoin[{output, case["ID"] <> "-" <> method <> ".wxf"}]];
    Print[record["Status"], " / ", record["CoefficientClassification"], " / ", elapsed, " s"];
    If[FailureQ[saved], Print[InputForm[saved]]];
    Append[record, "CheckpointSaved" -> StringQ[saved]]
  ];

  {wallSeconds, records} = AbsoluteTiming[Flatten[Table[runCase[case, method, limit],
    {case, cases}, {method, strategies}], 1]];
  failed = AnyTrue[records, #["Status"] === "Failed" || !#["CheckpointSaved"] ||
    !(#["Control"] === Null || (AssociationQ[#["Control"]] && AllTrue[Values[#["Control"]], TrueQ])) &];
  summary = <|"WolframVersion" -> $Version,
    "TimeLimitSecondsPerCaseAndStrategy" -> limit, "WallSeconds" -> wallSeconds,
    "Reconstruct" -> reconstruct, "Domain" -> "Complexes",
    "CaseCount" -> Length[cases], "RunCount" -> Length[records], "Runs" -> records|>;
  If[Export[FileNameJoin[{output, "summary.json"}], summary, "RawJSON"] === $Failed || failed, Exit[1]];
];
