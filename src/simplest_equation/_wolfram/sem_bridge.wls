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

(* Preview notation without evaluating a user expression. *)
previewTeX[str_String] := Module[{held, tex},
  If[StringContainsQ[str, "\\!" | "\\("],
    Return[<|"ok" -> False|>]];
  Block[{$Context = "SEMUser`", $ContextPath = {"SEMUser`", "System`"}},
    held = Quiet[ToExpression[normalizePrimes[str], InputForm, HoldComplete]];
    If[!MatchQ[held, HoldComplete[Except[_CompoundExpression]]], Return[<|"ok" -> False|>]];
    tex = Quiet[Check[ToString[TeXForm[held /. HoldComplete -> HoldForm]], $Failed]]];
  If[StringQ[tex], <|"ok" -> True, "latex" -> tex|>, <|"ok" -> False|>]
];

(* Convert arbitrary Wolfram expression to clean readable string without internal context prefixes. *)
cleanStr[expr_] := Module[{s = ToString[expr, InputForm]},
  StringReplace[s, {"SEMUser`" -> "", "SimplestEquation`Private`" -> ""}]
];

(* Large trees are already reduced. Use Wolfram's built-in TeX emitter
   instead of repeatedly walking the same subtrees in the display formatter. *)
structuralTeX[expr_] := Block[{$ContextPath=Join[{"SEMUser`","SimplestEquation`Private`"},$ContextPath]},
  ToString[TeXForm[expr]]];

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

pairedFormulaNotation[expr_, sign_, label_] := Module[
 {render, affineQ, direct, paths, subexpressions, upper, placeholders, replacements, aliases},
 render[value_, aliases_: <||>] := SimplestEquation`Private`semAtomTeX[
   value, Global`$$NoTarget$$, Global`$$NoVar$$, "y", aliases];
 affineQ[value_] := PolynomialQ[value,sign] && Exponent[value,sign]===1;
 direct[value_, upperSign_: Automatic] := Module[{base=value/.sign->0, term, positive, latex, naturalSign},
   term=Coefficient[value,sign];
   positive=SimplestEquation`Private`presentationUnsigned[term];
   naturalSign=If[positive===term,1,-1];
   latex=render[positive];
   If[Head[positive]===Plus,latex="\\left("<>latex<>"\\right)"];
   <|"tex"->If[base===0,"",render[base]<>" "]<>
     If[upperSign===Automatic || upperSign===naturalSign,"\\pm ","\\mp "]<>latex,
     "upper_sign"->naturalSign|>
 ];
 If[affineQ[expr],Return[direct[expr]]];
 If[SimplestEquation`Private`presentationScoped[expr],
   Return[<|"tex"->render[expr,<|sign->label|>]|>]];
 (* The highest affine ancestors are disjoint. They can share one choice
    even when the complete expression is a quotient or has a nonlinear head. *)
 paths=DeleteDuplicates[Function[position,
   SelectFirst[Table[Take[position,n],{n,Length[position]}],affineQ[Extract[expr,#]]&]]
   /@ Position[expr,sign,{0,Infinity},Heads->False]];
 subexpressions=Extract[expr,paths];
 upper=direct[First[subexpressions]]["upper_sign"];
 placeholders=Table[Unique["signedPart"],{Length[paths]}];
 replacements=Thread[paths->placeholders];
 aliases=AssociationThread[placeholders,
   ("\\left("<>direct[#,upper]["tex"]<>"\\right)")& /@ subexpressions];
 <|"tex"->render[ReplacePart[expr,replacements],aliases],"upper_sign"->upper,
   "correlated_signs"->(Length[paths]>1)|>
];

pairPresentationFormulas[strings_List] := Module[{rows,buckets,out,first,second,sign,expr,labels,label},
 rows=({#,parseUserExpr[#]}& /@ DeleteDuplicates[strings]);
 buckets=GatherBy[rows,SimplestEquation`Private`presentationSignShape[Last[#]]&];
 out=Reap[Do[
   {first,second}=pair;
   If[LeafCount[{Last[first],Last[second]}]>3000,Continue[]];
   sign=Unique["semPresentationSign"];
   expr=SimplestEquation`Private`presentationSignMerge[Last[first],Last[second],sign];
   If[expr===$Failed,Continue[]];
   labels=SimplestEquation`Private`semSymbolTeX /@
     SimplestEquation`Private`constantSymbols[{Last[first],Last[second]}];
   label=First[Complement[Table["\\epsilon_{"<>ToString[i]<>"}",{i,Length[labels]+1}],labels]];
   Sow[Join[<|"first"->First[first],"second"->First[second],"parameter"->label,
     "symbol"->cleanStr[sign],"formula"->cleanStr[expr]|>,pairedFormulaNotation[expr,sign,label]]],
   {bucket,buckets},{pair,Subsets[bucket,{2}]}]][[2]];
 <|"ok"->True,"pairs"->If[out==={},{},First[out]]|>
];

(* Build auxiliary equation Association from preset name or custom Wolfram expression. *)
buildAuxiliary[req_Association, wExpr_, zSym_] := Module[{auxSpec, eqExpr, kSym, p0, p1, p2, p3, p4, a1, a2, deg},
  auxSpec = Lookup[req, "auxiliary_equation", "riccati"];
  If[!StringQ[auxSpec], Throw[<|"ok" -> False, "error" -> "auxiliary_equation must be a string."|>]];
  Block[{$Context = "SEMUser`", $ContextPath = {"SEMUser`", "System`"}},
    Switch[ToLowerCase[StringTrim[auxSpec]],
      "linear",
        kSym = Symbol["SEMUser`semRate"];
        <|"Equation" -> (D[wExpr,zSym] == kSym wExpr), "Target" -> wExpr,
          "Preset" -> "linear", "Leading" -> kSym, "Parameters" -> {kSym}|>,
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
      SimplestEquation`ReducePDE[eqExpr, targetExpr, uSym, "Integrate" -> integrate, "MaxIntegrations" -> maxInt, "Domain" -> domExpr, "Assumptions" -> assumpExpr],
      SimplestEquation`ReducePDE[eqExpr, targetExpr, uSym, "WaveSubstitution" -> parseUserExpr[waveSub], "Integrate" -> integrate, "MaxIntegrations" -> maxInt, "Domain" -> domExpr, "Assumptions" -> assumpExpr]];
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

(* Automatic presets must not constrain an identically named ODE parameter.
   An explicit custom flow may intentionally share parameters. *)
independentPreset[aux_, orig_] := Module[{overlap, rules},
  overlap = Select[Lookup[aux, "Parameters", {}], !FreeQ[orig, #] &];
  If[overlap === {}, Return[aux]];
  rules = MapIndexed[Function[{param,id},With[{n=First[id]},
    param -> NestWhile[Function[x,Symbol["SEMUser`"<>SymbolName[x]<>"x"]],
      Symbol["SEMUser`semAux"<>ToString[n]],!FreeQ[orig,#]&]]],overlap];
  Join[aux, KeyTake[aux, {"Equation", "Leading", "Parameters"}] /. rules]
];

readingView[orig_,aux_,plan_] := Module[{rows},
 rows=Quiet[TimeConstrained[SimplestEquation`Private`readingProfiles[orig,aux,plan],10,{}]];
 If[!ListQ[rows],Return[{}]];
 Map[Function[row,<|"kind"->row["Kind"],"formulas"->(exprToTeX /@ row["Values"]),
   "expressions"->(cleanStr /@ row["Values"]),"conditions"->condToTeX[row["Guard"]],
   "domain"->condToTeX[row["Domain"]]|>],rows]
];

(* The reduction certificate may contain rational coefficients.
   Clear denominators explicitly before sending guards to CreateProblem. *)
polynomialReductionGuard[guard_] := And@@Map[Function[clause,
 If[MatchQ[clause,_Equal|_Unequal] && Length[clause]===2,
   With[{f=Together[Subtract@@(List@@clause)]},
     Denominator[f]!=0 && Head[clause][Numerator[f],0]],clause]],
 SimplestEquation`Private`guardAtoms[guard]];

automaticLogCandidates[orig_,w_] := Module[{rows,z=orig["Variable"]},
 rows=SimplestEquation`LogDerivativeReduction[
   Lookup[orig,"Residual",Lookup[orig,"Equation"]],orig["Target"],z,w];
 If[!ListQ[rows],Return[{}]];
 Map[Function[row,Module[{condition,candidate,scope,eq=row["Auxiliary"]},
   condition=polynomialReductionGuard[row["Condition"]];
   candidate=eq;
   scope="full";
   If[SimplestEquation`Private`autonomyOf[{candidate},z,{Head[w]}]=!="Autonomous",
     candidate=eq/.(row["LevelConstant"]->0);
     scope=If[SimplestEquation`Private`autonomyOf[{candidate},z,{Head[w]}]==="Autonomous",
       "zero_level","unresolved"]];
   <|"condition"->cleanStr[condition],"auxiliary"->cleanStr[eq],
     "candidate"->If[scope==="unresolved",Null,cleanStr[candidate]],
     "relation"->cleanStr[row["Relation"]],"scope"->scope|>]],
   rows]
];

(* Main dispatcher wrapped in Catch. *)
dispatch[req_] := Catch[Module[{action, zSym, wExpr, orig, auxSpec, auxAssoc, ansatzSpec, relAssoc,
    coeffStr, coeffList, leadGuard, problem, gn, gnUsed = False, timeLimit, includeLogs, includeLaTeX,
    sol, fams, formattedFams, solveSeconds, formatStarted, formattingTimes, bal, autoList, texBody = "", texDoc = "", ver, candStr, condStr, candExpr, condExpr,
    out, plotResult, logCandidates, mode, titleStr, meta, planIndex, planRow},

  If[!AssociationQ[req], Throw[<|"ok" -> False, "error" -> "Invalid JSON request."|>]];
  action = Lookup[req, "action", "solve"];
  If[action === "preview", Return[previewTeX[Lookup[req, "equation", ""]]]];
  If[action === "presentation_sign_pairs", Return[pairPresentationFormulas[Lookup[req,"formulas",{}]]]];
  zSym = parseUserExpr[Lookup[req, "variable", "z"]];
  wExpr = parseUserExpr[Lookup[req, "auxiliary_target", "q[z]"]];
  timeLimit = Lookup[req, "time_limit", "TimeLimit" /. Options[SimplestEquation`SolveProblem]];
  If[!NumericQ[timeLimit] || timeLimit <= 0,
    Throw[<|"ok"->False,"error"->"time_limit must be positive."|>]];
  includeLogs = TrueQ[Lookup[req, "include_logs", False]];
  includeLaTeX = TrueQ[Lookup[req, "include_latex", True]];

  Switch[action,
    "plot_sample",
      (* The Riccati preset uses its own K, distinct from System`K. *)
      Symbol["SEMUser`K"];
      plotResult = None;
      Do[
        plotResult=SimplestEquation`Private`plotSample[
          parseUserExpr[row["formula"]],
          And@@(parseUserExpr /@ Lookup[row,{"conditions","domain_condition","reality_condition"},"True"]),
          zSym,If[Lookup[req,"domain","complexes"]==="reals",Reals,Complexes],exprToTeX];
        If[AssociationQ[plotResult],Break[]],
        {row,Lookup[req,"sources",{}]}];
      <|"ok"->True,"sample"->Replace[plotResult,None->Null]|>,

    "log_derivative_reduction",
      orig = buildOriginal[req,zSym];
      autoList = SimplestEquation`LogDerivativeReduction[
        Lookup[orig,"Residual",Lookup[orig,"Equation"]],orig["Target"],orig["Variable"],wExpr];
      If[FailureQ[autoList],Throw[<|"ok"->False,"error"->cleanStr[autoList]|>]];
      <|"ok"->True,"reductions"->Map[Function[row,Map[cleanStr,
        Append[row,"Condition"->(Lookup[orig,"Assumptions",True] && row["Condition"])]]],
        Select[autoList,!SameQ[Lookup[orig,"Assumptions",True] && #["Condition"],False]&]]|>,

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
          "leading_latex" -> With[{eq=b["LeadingEquation"] /. b["Amplitude"] -> Global`A},
            If[Head[eq]===Equal,exprToTeX[First[eq]]<>" = "<>exprToTeX[Last[eq]],exprToTeX[eq]]],
          "leading_equation" -> cleanStr[Lookup[b, "LeadingEquation", Null]],
          "fuchs_indices" -> cleanStr[Lookup[b, "FuchsIndices", Null]]
        |>], If[ListQ[bal], bal, {}]],
        "suggested_ansatzes" -> If[ListQ[autoList],
          Map[Function[a, <|
            "pole_order" -> Lookup[a, "PoleOrder", Null],
            "relation_latex" -> With[{cs=Lookup[a,"Coefficients",{}]},
              exprToTeX[a["Relation"] /. MapIndexed[(#1 -> Symbol["Global`semA"<>ToString[First[#2]-1]])&,cs]]],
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
        KeyTake[orig, {"Equation", "Residual", "Target", "Variable", "Assumptions", "Domain","InputDenominators"}],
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

    "solve" | "export_latex" | "scan_plan",
      orig = buildOriginal[req, zSym];
      displayOriginal = orig;
      logCandidates = If[action==="scan_plan" && TrueQ[Lookup[req,"detect_log_derivative",False]],
        automaticLogCandidates[orig,wExpr],{}];
      energyModel = SimplestEquation`Private`conservativePotential[orig];
      auxAssoc = buildAuxiliary[req, wExpr, orig["Variable"]];
      If[action === "scan_plan" || KeyExistsQ[req,"plan_index"],
        auxAssoc = independentPreset[auxAssoc, orig]];
      If[KeyExistsQ[auxAssoc, "Leading"],
        leadGuard = (auxAssoc["Leading"] != 0);
        orig["Assumptions"] = Simplify[orig["Assumptions"] && leadGuard]];
      planIndex = Lookup[req,"plan_index",None];
      If[action === "scan_plan" || planIndex =!= None,
        autoList = SimplestEquation`AnsatzPlan[orig,auxAssoc];
        If[!ListQ[autoList],
          Throw[<|"ok"->False,"error"->("Unsupported search: " <> cleanStr[autoList] <> ". Supply an explicit relation.")|>]];
        If[action === "scan_plan" && autoList === {},
          Throw[<|"ok"->True,"plans"->{},"status"->"NoBasis","reason"->"No compatible basis for this flow.","log_reductions"->logCandidates|>]];
        If[action === "scan_plan",
          Throw[<|"ok"->True,"reading"->readingView[orig,auxAssoc,autoList],"log_reductions"->logCandidates,"plans"->Map[Function[row,<|
            "basis"->cleanStr[row["Monomials"]],"guard"->cleanStr[row["Guard"]],
            "orders"->row["Orders"]|>],autoList]|>]];
        If[!IntegerQ[planIndex] || !Between[planIndex,{1,Length[autoList]}],
          Throw[<|"ok"->False,"error"->"Invalid plan index"|>]];
        planRow = autoList[[planIndex]]];
      ansatzSpec = Lookup[req, "ansatz", "auto"];
      Which[
        planIndex =!= None,
          relAssoc = planRow,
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
      problem = SimplestEquation`PlannedProblem[
        KeyTake[orig, {"Equation", "Residual", "Target", "Variable", "Assumptions", "Domain","InputDenominators"}],
        KeyTake[auxAssoc, {"Equation", "Target"}],
        relAssoc];
      If[FailureQ[problem], Throw[<|"ok" -> False, "error" -> "CreateProblem failed: " <> cleanStr[problem]|>]];
      gn = None;
      If[TrueQ[Lookup[req, "gauge_normalize", False]],
        gn = SimplestEquation`GaugeNormalizeProblem[problem];
        If[TrueQ[gn["Normalized"]],
          problem = gn["Problem"]; gnUsed = True]];
      {solveSeconds,sol} = AbsoluteTiming[SimplestEquation`SolveProblem[problem,"TimeLimit"->timeLimit]];
      formatStarted=AbsoluteTime[];

      If[FailureQ[sol], Throw[<|"ok" -> False, "error" -> "SolveProblem failed: " <> cleanStr[sol]|>]];
      fams = If[TrueQ[Lookup[req,"batch",False]], SimplestEquation`BatchFamilies[sol,"Canonical"->TrueQ[Lookup[req,"canonical",True]]],
        SimplestEquation`SolutionFamilies[sol, "Canonical" -> TrueQ[Lookup[req, "canonical", True]]]];
      fams=Map[Function[f,Append[f,"Conditions"->SimplestEquation`Private`sourceGuard[f]]],fams];
      formattingTimes = <||>;
      formattedFams = Module[{renderExpr,renderCond,displayParts,chartFor,energyFor,viewFor,projectionFor,timed,shortForm,buildShort,presentationView,protected},
        SetAttributes[timed,HoldRest];
        timed[label_,expr_]:=Module[{seconds,result},
          {seconds,result}=AbsoluteTiming[expr];
          AssociateTo[formattingTimes,label->(Lookup[formattingTimes,label,0]+seconds)];
          result];
        (* Equal expressions and conditions recur across verification branches. *)
        renderExpr[expr_]:=renderExpr[expr]=timed["latex",If[LeafCount[expr]>240,structuralTeX[expr],exprToTeX[expr]]];
        renderCond[expr_]:=renderCond[expr]=timed["latex",If[LeafCount[expr]>240,structuralTeX[expr],condToTeX[expr]]];
        viewFor[formula_,guard_]:=viewFor[formula,guard]=
          timed["compact",SimplestEquation`Private`compactDisplay[formula,guard,orig["Variable"]]];
        projectionFor[view_]:=projectionFor[view]=
          timed["projection",SimplestEquation`Private`projectedSolution[displayOriginal,view]];
        chartFor[formula_]:=chartFor[formula]=timed["chart",Quiet[TimeConstrained[
          SimplestEquation`Private`generatorChart[formula,orig["Variable"],ToString[#,InputForm]&],5,Null]]];
        energyFor[formula_,definitions_]:=energyFor[formula,definitions]=
          If[energyModel===None,Null,timed["energy",Quiet[TimeConstrained[
            Replace[SimplestEquation`Private`energyCertificate[
              energyModel,{formula,{definitions,{}}},orig["Variable"]],None->Null],5,Null]]]];
        shortForm[formula_,guard_,hint_]:=buildShort[formula,Sort[DeleteDuplicates[
          SymbolName /@ SimplestEquation`Private`constantSymbols[{displayOriginal,formula,guard,hint}]]],hint];
        buildShort[formula_,names_,hint_]:=buildShort[formula,names,hint]=Module[
          {row,candidates,score,originalSize,encoding},
          If[!FreeQ[formula,_Root],
            row=SimplestEquation`Private`rootNotationTeX[formula,names];
            If[AssociationQ[row],Return[row]]];
          score[x_]:=StringLength[x["formula_latex"]]+Total[StringLength/@x["definitions_latex"]];
          encoding[item_]:=Module[{rules=item["Definitions"],aliases,format},
            aliases=AssociationThread[First/@rules,
              Table["F_{"<>ToString[i]<>"}",{i,
                Take[Select[Range[Length[names]+Length[rules]+1],
                  !MemberQ[names,"F"<>ToString[#]] && !MemberQ[names,"F_"<>ToString[#]]&],Length[rules]]}]];
            format[value_]:=SimplestEquation`Private`semAtomTeX[value,
              Global`$$NoTarget$$,Global`$$NoVar$$,"y",aliases];
            <|"formula_latex"->format[item["Formula"]],
              "definitions_latex"->(format[First[#]]<>" = "<>format[Last[#]]& /@ rules)|>];
          candidates={SimplestEquation`Private`compactDefinitions[formula,names]};
          If[MatchQ[hint,{_,{_Rule..}}],
            With[{expanded=First[hint]/.Last[hint]},
              If[formula===expanded || (LeafCount[{formula,expanded}]<=1000 &&
                   TrueQ[Quiet[Cancel[formula-expanded]===0]]),
                AppendTo[candidates,<|"Formula"->First[hint],
                  "Definitions"->Select[Last[hint],!FreeQ[First[hint],First[#]]&]|>]]]];

          candidates=encoding /@ Cases[candidates,_Association];
          If[candidates==={},Return[Null]];
          row=First[MinimalBy[candidates,score]];originalSize=StringLength[renderExpr[formula]];
          If[score[row]<originalSize,row,Null]
        ];
        displayParts[parts_]:=Map[Function[item,
          <|"key"->cleanStr[item],"canonical"->cleanStr[SimplestEquation`Private`displayClauseKey[item]],
            "tex"->renderCond[item]|>],parts,{2}];
        protected=SymbolName /@ SimplestEquation`Private`constantSymbols[displayOriginal];
        presentationView[formula_,parts_,hint_,constants_]:=Module[{rules,normalized,conditions,valueCoordinate},
          rules=SimplestEquation`Private`presentationCoordinateRules[formula,{parts,hint},protected];
          {normalized,conditions}=({formula,parts}/.rules);
          {normalized,conditions,valueCoordinate}=SimplestEquation`Private`canonicalPresentation[
            normalized,conditions,orig["Variable"],protected,constants,Lookup[orig,"Domain",Complexes]];
          <|"symbolic"->True,"value_coordinate"->valueCoordinate,"formula"->cleanStr[normalized],"tex"->renderExpr[normalized],
            "guard"->cleanStr[And@@Flatten[conditions,1]],
            "compact"->shortForm[normalized,And@@Flatten[conditions,1],hint/.rules],
            "parts"->displayParts[conditions]|>];
        Block[{SimplestEquation`Private`$semStructuralTeX=True,SimplestEquation`Private`semAtomCache},
          SimplestEquation`Private`semAtomCache[args___]:=
            SimplestEquation`Private`semAtomCache[args]=SimplestEquation`Private`semAtomRender[args];
          MapIndexed[Function[{f, idx}, <|
        "index" -> First[idx],
        "inverse_constant_rules" -> cleanStr[Lookup[f,"InverseConstantRules",{}]],
        "source" -> ToString[Lookup[f, "Source", ""]],
        "method" -> ToString[Lookup[f, "AuxiliaryMethod", ""]],
        "status" -> ToString[Lookup[f, "Status", ""]],
        "presentation" -> Module[{guard=SimplestEquation`Private`fullGuard[f],view,hint,constants},
          constants=Lookup[f,"IntegrationConstants",{}];
          view=viewFor[f["Formula"],guard];
          hint=Lookup[f,"PresentationRelation",None];
          Join[presentationView[First[view],Last[view],hint,constants],
            <|"projection"->With[{row=projectionFor[view]},
              If[AssociationQ[row],
                presentationView[row["Formula"],SimplestEquation`Private`displayGuardParts[row["Condition"]],hint,constants],
                Null]],
            "guard_keys"->timed["guards",SimplestEquation`Private`guardKeys[And@@Flatten[Last[view],1]]],
            "chart"->chartFor[f["Formula"]],
            "energy"->energyFor[First[view],First[Last[view]]]|>]],
        "formula" -> cleanStr[Lookup[f, "Formula", Null]],
        "formula_latex" -> renderExpr[Lookup[f, "Formula", Null]],
        "conditions" -> cleanStr[Lookup[f, "Conditions", True]],
        "conditions_latex" -> renderCond[Lookup[f, "Conditions", True]],
        "domain_condition" -> cleanStr[Lookup[f, "DomainCondition", True]],
        "domain_condition_latex" -> renderCond[Lookup[f, "DomainCondition", True]],
        "reality_condition" -> cleanStr[Lookup[f, "RealityCondition", True]],
        "reality_condition_latex" -> renderCond[Lookup[f, "RealityCondition", True]],
        "integration_constants" -> (cleanStr /@ Lookup[f, "IntegrationConstants", {}])
      |>], fams]]];
      titleStr = Lookup[req, "title", "Simplest Equation Method Solution"];
      meta = <|"Title" -> titleStr|>;
      If[KeyExistsQ[orig, "OriginalPDE"],
        meta["OriginalPDE"] = orig["OriginalPDE"];
        meta["PDETarget"] = orig["PDETarget"];
        meta["PDEVariables"] = orig["PDEVariables"];
        meta["WaveSubstitution"] = orig["WaveSubstitution"]];
      If[!TrueQ[Lookup[req,"batch",False]] && (includeLaTeX || action === "export_latex"),
        texBody = Check[SimplestEquation`ToLaTeXContent[sol, "Metadata" -> meta, "Canonical" -> TrueQ[Lookup[req, "canonical", True]]], ""];
        If[!StringQ[texBody], texBody = "% LaTeX export failed: " <> cleanStr[texBody]];
        texDoc = SimplestEquation`ToLaTeXWrapper[texBody, "Title" -> titleStr, "Inline" -> True]];
      out = <|
        "ok" -> True,
        "action" -> action,
        "status" -> ToString[Lookup[sol, "Status", "Unknown"]],
        "coverage" -> ToString[Lookup[Lookup[sol, "Reconstruction", <||>], "Coverage", "Unknown"]],
        "variable" -> exprToTeX[orig["Variable"]],
        "quartic_parameters" -> Replace[SimplestEquation`Private`quarticParameters[energyModel],
          {{aa_,bb_}:>(exprToTeX /@ {aa,bb}),None->Null}],
        "reduced_ode" -> cleanStr[problem["Original"]],
        "reduced_ode_latex" -> eqToTeX[problem["Original"], problem["Target"], problem["Variable"]],
        "auxiliary_equation" -> cleanStr[problem["Auxiliary"]],
        "auxiliary_equation_latex" -> eqToTeX[problem["Auxiliary"], problem["AuxiliaryTarget"], problem["Variable"]],
        "auxiliary_preset" -> auxAssoc["Preset"],
        "ansatz" -> cleanStr[problem["Relation"]],
        "ansatz_latex" -> exprToTeX[problem["Relation"]],
        "original_pde_latex" -> If[KeyExistsQ[orig, "OriginalPDE"],
          SimplestEquation`FormatEquationLaTeX[orig["OriginalPDE"], orig["PDETarget"],
            First[orig["PDEVariables"]], "PDEVariables" -> orig["PDEVariables"]], Null],
        "wave_profile_latex" -> If[KeyExistsQ[orig, "PDETarget"],
          exprToTeX[orig["PDETarget"]] <> " = " <>
            exprToTeX[orig["Target"] /. (orig["Variable"] -> Last[parseUserExpr[orig["WaveSubstitution"]]])], Null],
        "wave_substitution_latex" -> If[KeyExistsQ[orig, "WaveSubstitution"],
          exprToTeX[parseUserExpr[orig["WaveSubstitution"]]], Null],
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
        "solve_seconds" -> solveSeconds,
        "verification_work" -> Lookup[sol,"VerificationWork",<||>],
        "format_seconds" -> N[AbsoluteTime[]-formatStarted],
        "format_timings" -> formattingTimes,
        "families" -> formattedFams,
        "unresolved_count" -> Length[Lookup[sol, "Unresolved", {}]],
        "unresolved_reasons" -> (KeyTake[#, {"Operation", "Reason", "Stage"}] & /@
          Cases[Lookup[sol, "Unresolved", {}], _Association])
      |>;
      If[!TrueQ[Lookup[req,"batch",False]] && (includeLaTeX || action === "export_latex"),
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

(* One private directory per search. Only complete JSON files cross the boundary. *)
processRequest[] := Module[{input=Import[reqPath,"RawJSON"], answer},
 answer=TimeConstrained[dispatch[input], Lookup[input,"worker_seconds",Infinity],
   <|"ok"->False,"error"->"Candidate exceeded the process budget","exception"->"EngineTimeoutError"|>];
 If[!AssociationQ[answer],answer=<|"ok"->False,"error"->"Invalid kernel result"|>];
 writeJSON[Append[answer,"kernel_version"->$Version]];
 TrueQ[answer["ok"]]
];
If[MemberQ[args,"worker"],
 Module[{root=DirectoryName[reqPath], idle, serial=0, ready},
   While[True,
     serial++;
     reqPath=FileNameJoin[{root,ToString[serial]<>".in"}];
     ready=FileNameJoin[{root,ToString[serial]<>".out"}];
     idle=AbsoluteTime[]+120;
     While[!FileExistsQ[reqPath],
       If[!DirectoryQ[root] || FileExistsQ[FileNameJoin[{root,"stop"}]] || AbsoluteTime[]>idle,Exit[0]];
       Pause[0.04]];
     processRequest[];
     If[!DirectoryQ[root],Exit[0]];
     RenameFile[respPath,ready]]],
 Exit[If[processRequest[],0,1]]];
