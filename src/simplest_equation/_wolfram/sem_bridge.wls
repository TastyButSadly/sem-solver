(* Isolated Wolfram Language JSON bridge used by the `simplest_equation` Python package.
   Usage: wolframscript [-local <kernel>] -file sem_bridge.wls <request.json> <response.json>
   The paclet location is taken from the SEM_PACLET_ROOT environment variable (set by the
   Python engine); otherwise a `SimplestEquation` directory next to this script or in the
   parent directory (repository checkout) is used.
   All user expressions are parsed inside the dedicated SEMUser` context so user
   parameter names (a, b, p1, r, s, t, u, w, z, ...) never collide with solver symbols. *)

Quiet[Block[{$Output = {}}, Null]];
args = If[ListQ[$ScriptCommandLine] && Length[$ScriptCommandLine] >= 2,
  Rest[$ScriptCommandLine],
  Drop[$CommandLine, FirstPosition[$CommandLine, _?(StringQ[#] && StringEndsQ[#, "sem_bridge.wls"] &), {Length[$CommandLine]}, {1}, Heads -> False][[1]]]];
If[Length[args] < 2,
  WriteString["stderr", "Usage: sem_bridge.wls <request.json> <response.json>\n"];
  Exit[2]];
reqPath = args[[1]];
respPath = args[[2]];
bridgeDir = DirectoryName[$InputFileName];
pacletRoot = SelectFirst[
  DeleteCases[{
    With[{e = Environment["SEM_PACLET_ROOT"]}, If[StringQ[e] && e =!= "", e, Nothing]],
    FileNameJoin[{bridgeDir, "SimplestEquation"}],
    FileNameJoin[{DirectoryName[bridgeDir], "SimplestEquation"}]}, Nothing],
  FileExistsQ[FileNameJoin[{#, "Kernel", "SimplestEquation.wl"}]] &, $Failed];

toJSONSafe[a_Association] := Association[KeyValueMap[ToString[#1] -> toJSONSafe[#2] &, a]];
toJSONSafe[l_List] := toJSONSafe /@ l;
toJSONSafe[x : (_String | _Integer | _Real | True | False | Null)] := x;
toJSONSafe[x_] := cleanStr[x];

writeJSON[assoc_] := Module[{safe = toJSONSafe[assoc], txt},
  txt = Check[ExportString[safe, "RawJSON"], $Failed];
  If[!StringQ[txt],
    txt = ExportString[<|"ok" -> False, "error" -> "JSON serialization failed: " <> cleanStr[safe]|>, "RawJSON"]];
  Export[respPath, txt, "Text", CharacterEncoding -> "UTF-8"]
];

If[pacletRoot === $Failed,
  writeJSON[<|"ok" -> False, "error" -> "SimplestEquation paclet not found (set SEM_PACLET_ROOT)."|>];
  Exit[1]];
If[Get[FileNameJoin[{pacletRoot, "Kernel", "SimplestEquation.wl"}]] === $Failed,
  writeJSON[<|"ok" -> False, "error" -> "Failed to load SimplestEquation package from " <> pacletRoot|>];
  Exit[1]];

(* Parse Wolfram expression string inside SEMUser` context safely.
   Converts prime derivative notation like y''''[z] to Derivative[4][y][z] for InputForm. *)
normalizePrimes[str_String] := StringReplace[str,
  name : (LetterCharacter ..) ~~ primes : Repeated["'"] ~~ "[" :>
    "Derivative[" <> ToString[StringLength[primes]] <> "][" <> name <> "]["];

parseUserExpr[str_String] := Module[{res, norm},
  If[StringTrim[str] === "", Return[Null]];
  norm = normalizePrimes[str];
  Block[{$Context = "SEMUser`", $ContextPath = {"SEMUser`", "System`"}},
    res = ToExpression[norm, InputForm]];
  If[res === $Failed,
    Throw[<|"ok" -> False, "error" -> "Failed to parse expression: " <> str <> " (normalized: " <> norm <> ")"|>]];
  res
];

(* Convert arbitrary Wolfram expression to clean readable string without internal context prefixes. *)
cleanStr[expr_] := Module[{s = ToString[expr, InputForm]},
  StringReplace[s, {"SEMUser`" -> "", "SimplestEquation`Private`" -> ""}]
];

(* Reuse SimplestEquation's Kudryashov-style LaTeX formatter (LaTeX.wl) safely. *)
exprToTeX[expr_] := Module[{s},
  If[expr === Null || expr === None, Return[""]];
  s = Quiet[Check[
    SimplestEquation`Private`semAtomTeX[expr, Global`$$NoTarget$$, Global`$$NoVar$$, "y", <||>],
    ToString[TeXForm[expr]]]];
  If[StringQ[s], StringReplace[s, {"SEMUser`" -> "", "SimplestEquation`Private`" -> ""}], cleanStr[expr]]
];

condToTeX[cond_] := Module[{s},
  If[cond === True || cond === Null, Return[""]];
  s = Quiet[Check[SimplestEquation`FormatConditionLaTeX[cond], ToString[TeXForm[cond]]]];
  If[StringQ[s], StringReplace[s, {"SEMUser`" -> "", "SimplestEquation`Private`" -> ""}], cleanStr[cond]]
];

eqToTeX[expr_, target_, var_] := Module[{s},
  If[expr === Null || expr === None, Return[""]];
  s = Quiet[Check[SimplestEquation`FormatEquationLaTeX[expr, target, var], exprToTeX[expr]]];
  If[StringQ[s], StringReplace[s, {"SEMUser`" -> "", "SimplestEquation`Private`" -> ""}], cleanStr[expr]]
];

(* Build auxiliary equation Association from preset name or custom Wolfram expression. *)
buildAuxiliary[req_Association, wExpr_, zSym_] := Module[{auxSpec, eqExpr, kSym, p0, p1, p2, p3, p4, a1, a2, deg},
  auxSpec = Lookup[req, "auxiliary_equation", "riccati"];
  If[!StringQ[auxSpec], Throw[<|"ok" -> False, "error" -> "auxiliary_equation must be a string."|>]];
  Block[{$Context = "SEMUser`", $ContextPath = {"SEMUser`", "System`"}},
    Switch[ToLowerCase[StringTrim[auxSpec]],
      "riccati",
        kSym = Symbol["SEMUser`K"];
        <|"Equation" -> (D[wExpr, zSym] == kSym - wExpr^2), "Target" -> wExpr, "Preset" -> "riccati", "Parameters" -> {kSym}|>,
      "riccati_full",
        {p0, p1, p2} = Symbol /@ {"SEMUser`p0", "SEMUser`p1", "SEMUser`p2"};
        <|"Equation" -> (D[wExpr, zSym] == p0 + p1 wExpr + p2 wExpr^2), "Target" -> wExpr, "Preset" -> "riccati_full", "Parameters" -> {p0, p1, p2}, "Leading" -> p2|>,
      "cubic",
        {p0, p1} = Symbol /@ {"SEMUser`g2", "SEMUser`g3"};
        <|"Equation" -> (D[wExpr, zSym]^2 == 4 wExpr^3 - p0 wExpr - p1), "Target" -> wExpr, "Preset" -> "cubic", "Parameters" -> {p0, p1}|>,
      "cubic_full",
        {p0, p1, p2, p3} = Symbol /@ {"SEMUser`p0", "SEMUser`p1", "SEMUser`p2", "SEMUser`p3"};
        <|"Equation" -> (D[wExpr, zSym]^2 == p0 + p1 wExpr + p2 wExpr^2 + p3 wExpr^3), "Target" -> wExpr, "Preset" -> "cubic_full", "Parameters" -> {p0, p1, p2, p3}, "Leading" -> p3|>,
      "quartic",
        {p1, p2, p3} = Symbol /@ {"SEMUser`r", "SEMUser`s", "SEMUser`t"};
        <|"Equation" -> (D[wExpr, zSym]^2 == wExpr^4 + p1 wExpr^2 + p2 wExpr + p3), "Target" -> wExpr, "Preset" -> "quartic", "Parameters" -> {p1, p2, p3}|>,
      "quartic_full",
        {p0, p1, p2, p3, p4} = Symbol /@ {"SEMUser`p0", "SEMUser`p1", "SEMUser`p2", "SEMUser`p3", "SEMUser`p4"};
        <|"Equation" -> (D[wExpr, zSym]^2 == p0 + p1 wExpr + p2 wExpr^2 + p3 wExpr^3 + p4 wExpr^4), "Target" -> wExpr, "Preset" -> "quartic_full", "Parameters" -> {p0, p1, p2, p3, p4}, "Leading" -> p4|>,
      "bernoulli",
        {a1, a2} = Symbol /@ {"SEMUser`a1", "SEMUser`a2"};
        deg = Lookup[req, "bernoulli_degree", 3];
        If[!IntegerQ[deg] || deg < 2, deg = 3];
        <|"Equation" -> (D[wExpr, zSym] == a1 wExpr + a2 wExpr^deg), "Target" -> wExpr, "Preset" -> "bernoulli", "Parameters" -> {a1, a2}, "Leading" -> a2|>,
      _,
        eqExpr = parseUserExpr[auxSpec];
        If[Head[eqExpr] =!= Equal, eqExpr = (eqExpr == 0)];
        <|"Equation" -> eqExpr, "Target" -> wExpr, "Preset" -> "custom"|>
    ]
  ]
];

(* Normalize target equation (ODE or PDE via ReducePDE). *)
buildOriginal[req_Association, zSym_] := Module[
  {eqStr, eqExpr, isPDE, targetStr, targetExpr, pdeVars, waveSub, integrate, maxInt, reduced, uSym, assumpStr, assumpExpr, domStr, domExpr},
  eqStr = Lookup[req, "equation", ""];
  If[!StringQ[eqStr] || StringTrim[eqStr] === "",
    Throw[<|"ok" -> False, "error" -> "Missing required field: equation"|>]];
  eqExpr = parseUserExpr[eqStr];
  targetStr = Lookup[req, "target", "u[z]"];
  targetExpr = parseUserExpr[targetStr];
  domStr = ToLowerCase[ToString[Lookup[req, "domain", "complexes"]]];
  domExpr = If[MemberQ[{"real", "reals", "r"}, domStr], Reals, Complexes];
  assumpStr = Lookup[req, "assumptions", "True"];
  assumpExpr = If[StringQ[assumpStr] && StringTrim[assumpStr] =!= "", parseUserExpr[assumpStr], True];
  isPDE = TrueQ[Lookup[req, "is_pde", False]] || (Length[targetExpr] >= 2);
  If[isPDE,
    uSym = parseUserExpr[Lookup[req, "ode_target", "y[z]"]];
    integrate = TrueQ[Lookup[req, "integrate", True]];
    maxInt = Lookup[req, "max_integrations", 2];
    waveSub = Lookup[req, "wave_substitution", Automatic];
    reduced = If[waveSub === Automatic || waveSub === Null || waveSub === "",
      SimplestEquation`ReducePDE[eqExpr, targetExpr, uSym, "Integrate" -> integrate, "MaxIntegrations" -> maxInt, "Domain" -> domExpr],
      SimplestEquation`ReducePDE[eqExpr, targetExpr, uSym, "WaveSubstitution" -> parseUserExpr[waveSub], "Integrate" -> integrate, "MaxIntegrations" -> maxInt, "Domain" -> domExpr]];
    If[FailureQ[reduced],
      Throw[<|"ok" -> False, "error" -> "ReducePDE failed: " <> cleanStr[reduced]|>]];
    <|"Residual" -> reduced["Residual"], "Target" -> reduced["Target"], "Variable" -> reduced["Variable"],
      "Assumptions" -> Simplify[reduced["Assumptions"] && assumpExpr], "Domain" -> domExpr,
      "WaveSubstitution" -> cleanStr[reduced["WaveSubstitution"]],
      "IntegrationCount" -> reduced["IntegrationCount"],
      "IntegrationConstants" -> (cleanStr /@ reduced["IntegrationConstants"]),
      "OriginalPDE" -> eqExpr, "PDETarget" -> targetExpr, "PDEVariables" -> (List @@ targetExpr)|>,
    <|"Equation" -> If[Head[eqExpr] === Equal, eqExpr, eqExpr == 0],
      "Target" -> targetExpr, "Variable" -> zSym,
      "Assumptions" -> assumpExpr, "Domain" -> domExpr|>
  ]
];

(* Main dispatcher wrapped in Catch. *)
result = Catch[Module[{req, action, zSym, wExpr, orig, auxSpec, auxAssoc, ansatzSpec, relAssoc,
    coeffStr, coeffList, leadGuard, problem, gn, gnUsed = False, timeLimit, includeLogs, includeLaTeX,
    sol, fams, formattedFams, bal, autoList, texBody = "", texDoc = "", ver, candStr, condStr, candExpr, condExpr,
    out, mode, titleStr, meta},
  req = Import[reqPath, "RawJSON"];
  If[!AssociationQ[req], Throw[<|"ok" -> False, "error" -> "Invalid JSON request."|>]];
  action = Lookup[req, "action", "solve"];
  zSym = parseUserExpr[Lookup[req, "variable", "z"]];
  wExpr = parseUserExpr[Lookup[req, "auxiliary_target", "q[z]"]];
  timeLimit = Lookup[req, "time_limit", 25];
  If[!NumericQ[timeLimit] || timeLimit <= 0, timeLimit = 25];
  includeLogs = TrueQ[Lookup[req, "include_logs", False]];
  includeLaTeX = TrueQ[Lookup[req, "include_latex", True]];

  Switch[action,
    "pole_balance",
      orig = buildOriginal[req, zSym];
      bal = SimplestEquation`PoleBalance[
        Lookup[orig, "Residual", Lookup[orig, "Equation"]], orig["Target"], orig["Variable"]];
      auxAssoc = buildAuxiliary[req, wExpr, orig["Variable"]];
      autoList = Quiet[SimplestEquation`AutoAnsatz[orig, KeyTake[auxAssoc, {"Equation", "Target"}]]];
      out = <|
        "ok" -> True,
        "action" -> "pole_balance",
        "reduced_ode" -> cleanStr[Lookup[orig, "Residual", Lookup[orig, "Equation"]]],
        "reduced_ode_latex" -> eqToTeX[Lookup[orig, "Residual", Lookup[orig, "Equation"]], orig["Target"], orig["Variable"]],
        "wave_substitution" -> Lookup[orig, "WaveSubstitution", Null],
        "integration_count" -> Lookup[orig, "IntegrationCount", 0],
        "pole_balance" -> Map[Function[b, <|
          "order" -> Lookup[b, "Order", Null],
          "leading_equation" -> cleanStr[Lookup[b, "LeadingEquation", Null]],
          "fuchs_indices" -> cleanStr[Lookup[b, "FuchsIndices", Null]]
        |>], If[ListQ[bal], bal, {}]],
        "suggested_ansatzes" -> If[ListQ[autoList],
          Map[Function[a, <|
            "pole_order" -> Lookup[a, "PoleOrder", Null],
            "relation" -> cleanStr[Lookup[a, "Relation", Null]],
            "coefficients" -> (cleanStr /@ Lookup[a, "Coefficients", {}])
          |>], autoList], {}]
      |>,

    "verify_solution",
      orig = buildOriginal[req, zSym];
      auxAssoc = buildAuxiliary[req, wExpr, orig["Variable"]];
      ansatzSpec = Lookup[req, "ansatz", ""];
      coeffStr = Lookup[req, "coefficients", ""];
      coeffList = If[ListQ[coeffStr], parseUserExpr /@ coeffStr,
        If[StringQ[coeffStr] && StringTrim[coeffStr] =!= "",
          parseUserExpr /@ StringTrim[StringSplit[coeffStr, ","]], {}]];
      relAssoc = <|"Relation" -> parseUserExpr[ansatzSpec], "Coefficients" -> coeffList|>;
      problem = SimplestEquation`CreateProblem[
        KeyTake[orig, {"Equation", "Residual", "Target", "Variable", "Assumptions", "Domain"}],
        KeyTake[auxAssoc, {"Equation", "Target"}],
        relAssoc];
      If[FailureQ[problem], Throw[<|"ok" -> False, "error" -> cleanStr[problem]|>]];
      candExpr = parseUserExpr[Lookup[req, "auxiliary_formula", ""]];
      condStr = Lookup[req, "conditions", "True"];
      condExpr = If[StringQ[condStr] && StringTrim[condStr] =!= "", parseUserExpr[condStr], True];
      ver = SimplestEquation`VerifySolution[problem, candExpr, condExpr];
      out = <|
        "ok" -> True,
        "action" -> "verify_solution",
        "status" -> ToString[Lookup[ver, "Status", "Unknown"]],
        "checks" -> Lookup[ver, "Checks", {}],
        "formula" -> cleanStr[Lookup[ver, "Formula", Null]],
        "formula_latex" -> exprToTeX[Lookup[ver, "Formula", Null]],
        "conditions" -> cleanStr[Lookup[ver, "Conditions", True]],
        "conditions_latex" -> condToTeX[Lookup[ver, "Conditions", True]],
        "domain_condition" -> cleanStr[Lookup[ver, "DomainCondition", True]],
        "domain_condition_latex" -> condToTeX[Lookup[ver, "DomainCondition", True]],
        "reality_condition" -> cleanStr[Lookup[ver, "RealityCondition", True]],
        "reality_condition_latex" -> condToTeX[Lookup[ver, "RealityCondition", True]],
        "residual_reason" -> ToString[Lookup[ver, "Reason", ""]]
      |>,

    "solve" | "export_latex",
      orig = buildOriginal[req, zSym];
      auxAssoc = buildAuxiliary[req, wExpr, orig["Variable"]];
      If[KeyExistsQ[auxAssoc, "Leading"],
        leadGuard = (auxAssoc["Leading"] != 0);
        orig["Assumptions"] = Simplify[orig["Assumptions"] && leadGuard]];
      ansatzSpec = Lookup[req, "ansatz", "auto"];
      Which[
        ansatzSpec === "auto" || ansatzSpec === Null || ansatzSpec === "",
          autoList = Quiet[SimplestEquation`AutoAnsatz[orig, KeyTake[auxAssoc, {"Equation", "Target"}]]];
          If[!ListQ[autoList] || autoList === {},
            Throw[<|"ok" -> False, "error" -> "AutoAnsatz could not determine an ansatz; provide ansatz and coefficients explicitly."|>]];
          relAssoc = KeyTake[First[autoList], {"Relation", "Coefficients", "InputDenominators"}],
        True,
          coeffStr = Lookup[req, "coefficients", ""];
          coeffList = If[ListQ[coeffStr], parseUserExpr /@ coeffStr,
            If[StringQ[coeffStr] && StringTrim[coeffStr] =!= "",
              parseUserExpr /@ StringTrim[StringSplit[coeffStr, ","]], {}]];
          relAssoc = <|"Relation" -> parseUserExpr[ansatzSpec], "Coefficients" -> coeffList|>
      ];
      problem = SimplestEquation`CreateProblem[
        KeyTake[orig, {"Equation", "Residual", "Target", "Variable", "Assumptions", "Domain"}],
        KeyTake[auxAssoc, {"Equation", "Target"}],
        relAssoc];
      If[FailureQ[problem], Throw[<|"ok" -> False, "error" -> "CreateProblem failed: " <> cleanStr[problem]|>]];
      gn = None;
      If[TrueQ[Lookup[req, "gauge_normalize", False]],
        gn = SimplestEquation`GaugeNormalizeProblem[problem];
        If[TrueQ[gn["Normalized"]],
          problem = gn["Problem"]; gnUsed = True]];
      sol = SimplestEquation`SolveProblem[problem, "TimeLimit" -> timeLimit];
      If[FailureQ[sol], Throw[<|"ok" -> False, "error" -> "SolveProblem failed: " <> cleanStr[sol]|>]];
      fams = SimplestEquation`SolutionFamilies[sol, "Canonical" -> TrueQ[Lookup[req, "canonical", True]]];
      formattedFams = MapIndexed[Function[{f, idx}, <|
        "index" -> First[idx],
        "source" -> ToString[Lookup[f, "Source", ""]],
        "method" -> ToString[Lookup[f, "AuxiliaryMethod", ""]],
        "status" -> ToString[Lookup[f, "Status", ""]],
        "formula" -> cleanStr[Lookup[f, "Formula", Null]],
        "formula_latex" -> exprToTeX[Lookup[f, "Formula", Null]],
        "conditions" -> cleanStr[Lookup[f, "Conditions", True]],
        "conditions_latex" -> condToTeX[Lookup[f, "Conditions", True]],
        "domain_condition" -> cleanStr[Lookup[f, "DomainCondition", True]],
        "domain_condition_latex" -> condToTeX[Lookup[f, "DomainCondition", True]],
        "reality_condition" -> cleanStr[Lookup[f, "RealityCondition", True]],
        "reality_condition_latex" -> condToTeX[Lookup[f, "RealityCondition", True]],
        "integration_constants" -> (cleanStr /@ Lookup[f, "IntegrationConstants", {}])
      |>], fams];
      titleStr = Lookup[req, "title", "Simplest Equation Method Solution"];
      meta = <|"Title" -> titleStr|>;
      If[KeyExistsQ[orig, "OriginalPDE"],
        meta["OriginalPDE"] = orig["OriginalPDE"];
        meta["PDETarget"] = orig["PDETarget"];
        meta["PDEVariables"] = orig["PDEVariables"];
        meta["WaveSubstitution"] = orig["WaveSubstitution"]];
      If[includeLaTeX || action === "export_latex",
        texBody = Check[SimplestEquation`ToLaTeXContent[sol, "Metadata" -> meta, "Canonical" -> TrueQ[Lookup[req, "canonical", True]]], ""];
        If[!StringQ[texBody], texBody = "% LaTeX export failed: " <> cleanStr[texBody]];
        texDoc = SimplestEquation`ToLaTeXWrapper[texBody, "Title" -> titleStr, "Inline" -> True]];
      out = <|
        "ok" -> True,
        "action" -> action,
        "status" -> ToString[Lookup[sol, "Status", "Unknown"]],
        "coverage" -> ToString[Lookup[Lookup[sol, "Reconstruction", <||>], "Coverage", "Unknown"]],
        "reduced_ode" -> cleanStr[problem["Original"]],
        "reduced_ode_latex" -> eqToTeX[problem["Original"], problem["Target"], problem["Variable"]],
        "auxiliary_equation" -> cleanStr[problem["Auxiliary"]],
        "auxiliary_equation_latex" -> eqToTeX[problem["Auxiliary"], problem["AuxiliaryTarget"], problem["Variable"]],
        "auxiliary_preset" -> auxAssoc["Preset"],
        "ansatz" -> cleanStr[problem["Relation"]],
        "ansatz_latex" -> exprToTeX[problem["Relation"]],
        "wave_substitution" -> Lookup[orig, "WaveSubstitution", Null],
        "integration_count" -> Lookup[orig, "IntegrationCount", 0],
        "gauge_normalized" -> gnUsed,
        "gauge_info" -> If[gnUsed, <|
          "mode" -> ToString[gn["GaugeMode"]],
          "eliminated_count" -> gn["EliminatedCount"],
          "lift_rules" -> cleanStr[gn["LiftRules"]],
          "forward_map" -> cleanStr[gn["ForwardMap"]]
        |>, Null],
        "family_count" -> Length[formattedFams],
        "families" -> formattedFams,
        "unresolved_count" -> Length[Lookup[sol, "Unresolved", {}]]
      |>;
      If[includeLaTeX || action === "export_latex",
        mode = ToLowerCase[ToString[Lookup[req, "latex_mode", "both"]]];
        If[MemberQ[{"content", "both"}, mode], out["latex_content"] = texBody];
        If[MemberQ[{"wrapper", "standalone", "both"}, mode], out["latex_document"] = texDoc];
        If[mode === "wrapper", out["latex_wrapper"] = SimplestEquation`ToLaTeXWrapper["", "Title" -> titleStr, "Inline" -> False,
          "ContentPath" -> Lookup[req, "content_path", "solutions-content.tex"]]]];
      If[includeLogs,
        out["steps"] = cleanStr[Lookup[sol, "Steps", <||>]];
        out["unresolved"] = cleanStr /@ Lookup[sol, "Unresolved", {}]];
      out,

    _,
      Throw[<|"ok" -> False, "error" -> "Unknown action: " <> ToString[action]|>]
  ]
]];

writeJSON[result];
Exit[If[TrueQ[Lookup[result, "ok", False]], 0, 1]];
