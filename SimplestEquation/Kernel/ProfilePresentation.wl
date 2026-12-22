(* Exact Kudryashov-style reductions for polynomial residuals in characteristic zero.
   Eliminates internal ansatz amplitudes FIRST, then auxiliary flow invariants, and
   ODE parameters LAST — using forced-nonzero unit promotion (a*D + 120 == 0 => a != 0,
   D = -120/a), pure quadratic scale reduction (nu*B^2 + 6 == 0 => B^2 -> -6/nu),
   contradiction pruning, and exact factored branch resolution. *)

profileFactors[p_] := First /@ Select[FactorList[p], !NumericQ[First[#]] &];

reduceEqModSquare[e_, x_, sqRhs_, cleanFn_] := Module[{fs = profileFactors[e]},
 If[fs === {}, Return[cleanFn[Numerator[Together[reduceModSquare[e, x, sqRhs]]]]]];
 Times @@ (cleanFn[Numerator[Together[reduceModSquare[#, x, sqRhs]]]] & /@ fs)
];
contradictoryBranchQ[eqs_List] := AnyTrue[eqs, NumberQ[#] && TrueQ[# != 0] &];

(* Reduce a polynomial expression modulo x^2 == rhs (replacing x^2 -> rhs everywhere). *)
reduceModSquare[expr_, x_, rhs_] := Module[{frac, num, den, rNum, rDen, c0, c1, conj},
 If[FreeQ[expr, x], Return[expr]];
 frac = Together[expr];
 num = Expand[Numerator[frac]]; den = Expand[Denominator[frac]];
 rNum = If[PolynomialQ[num, x], Expand[PolynomialRemainder[num, x^2 - rhs, x]], num];
 rDen = If[PolynomialQ[den, x], Expand[PolynomialRemainder[den, x^2 - rhs, x]], den];
 If[PolynomialQ[rDen, x] && Exponent[rDen, x] === 1,
  c0 = Coefficient[rDen, x, 0]; c1 = Coefficient[rDen, x, 1];
  If[c0 === 0,
   (* Denominator is c1*x: multiply num and den by x, then x^2 -> rhs *)
   rNum = Expand[PolynomialRemainder[Expand[rNum x], x^2 - rhs, x]];
   rDen = Expand[c1 rhs],
   (* Rationalize c0 + c1*x via conjugate c0 - c1*x *)
   conj = c0 - c1 x;
   rNum = Expand[PolynomialRemainder[Expand[rNum conj], x^2 - rhs, x]];
   rDen = Expand[c0^2 - c1^2 rhs]]];
 Together[rNum / rDen]
];

(* Exact branch splitting with contradiction pruning and optional resolution of coupled
   factored systems (like Kuramoto-Sivashinsky and KdV-Burgers). *)
profileCases[eqs_, units_: {}, depth_: 0, resolve_: True] := Module[
 {score, options, split, rest, branch, reduce, result, cleanF, hasCoupledFactor},
 score[sets_] := Max[0, Sequence @@ (LeafCount /@ Flatten[sets])];
 cleanF[p_] := If[p === 0, 0, Times @@ Complement[profileFactors[p], units]];
 If[eqs === {}, Return[{{}}]];
 If[contradictoryBranchQ[eqs], Return[{}]];
 hasCoupledFactor = TrueQ[resolve] && Length[eqs] >= 2 &&
  AnyTrue[eqs, Function[e, Module[{fs = profileFactors[e], others = DeleteCases[eqs, e]},
   2 <= Length[fs] <= 8 && AnyTrue[fs, Function[f,
     Module[{linVars = Select[Variables[f], Exponent[f, #] === 1 && NumberQ[Coefficient[f, #]] &]},
      linVars =!= {} && AnyTrue[others, !FreeQ[#, Alternatives @@ linVars] &]]]]]]];
 If[score[{eqs}] < 32 && !hasCoupledFactor, Return[{eqs}]];
 reduce[p_, f_] := Module[{vars, choices, linVar, cLin, rhs, remLin},
   vars = Select[Variables[f], NumberQ[Coefficient[f, #, Exponent[f, #]]] &];
   choices = Prepend[Factor[PolynomialRemainder[p, f, #]] & /@ vars, p];
   (* Also try exact rational substitution for linear factors c*v + d == 0 with numeric c != 0 *)
   linVar = SelectFirst[vars, Exponent[f, #] === 1 && NumberQ[Coefficient[f, #]] && TrueQ[Coefficient[f, #] != 0] &, None];
   If[linVar =!= None,
    cLin = Coefficient[f, linVar]; rhs = -(f /. linVar -> 0) / cLin;
    remLin = Factor[Numerator[Together[p /. linVar -> rhs]]];
    AppendTo[choices, remLin]];
   First@MinimalBy[choices, Function[t, LeafCount[t] - 20 Length[profileFactors[t]]]]];
 branch[f_] := Module[{raw, cleaned, sub},
   raw = DeleteCases[Prepend[reduce[#, f] & /@ rest, f], 0];
   cleaned = DeleteDuplicates[cleanF /@ raw];
   If[contradictoryBranchQ[cleaned], Return[Nothing, Module]];
   If[depth < 1 && TrueQ[resolve] && Length[cleaned] >= 2,
    (* Check if reducing produced a newly factored coupled equation on this branch *)
    sub = profileCases[cleaned, units, depth + 1, True];
    Sequence @@ sub,
    cleaned]];
 options = {{eqs}};
 Do[
  split = profileFactors[e];
  If[2 <= Length[split] <= 8,
   rest = DeleteCases[eqs, e];
   result = DeleteDuplicates[branch /@ split];
   If[result === {}, Return[{}, Module]];
   If[LeafCount[result] < 4 LeafCount[eqs] || hasCoupledFactor,
    AppendTo[options, result]]],
  {e, eqs}];
 If[hasCoupledFactor && Length[options] > 1,
  (* Prefer resolved coupled branches when they actually reduce max equation complexity *)
  First@MinimalBy[Rest[options], {score[#], LeafCount[#]} &],
  First@MinimalBy[options, {score[#], LeafCount[#]} &]]
];

(* Reorient definitions through invertible pivots to expose factors hidden
   by expanded parameter substitutions. Keep the defining equations intact. *)
profileFactorOnDefinitions[expr_,defs_,scales_,coords_,units_,hold_:None]:=Module[
 {rels,params,known,best=Factor[expr],cur=expr,choices,coef,rule,candidate,unitQ},
 known=Union[units,First/@Select[scales,Function[sd,Last[sd]=!=0 &&
   Complement[profileFactors[Numerator[Together[Last[sd]]]],units]==={}]]];
 unitQ[f_]:=f=!=0 && Complement[profileFactors[f],known]==={};
 rels=Join[(First[#]^2-Last[#]& /@ scales),
    (First[#]-Last[#]& /@ Select[defs,MemberQ[coords,First[#]]&])];
 rels=Numerator[Together[#]]& /@ rels;
 params=Complement[constantSymbols[rels],coords,{hold}];
 While[params=!={},
  choices=Reap[Do[If[Exponent[f,v]===1 && unitQ[coef=Coefficient[f,v,1]],
    Sow[{{LeafCount[f],-Max[Exponent[#,v]& /@ rels],LeafCount[Cancel[-(f/.v->0)/coef]]},v->Cancel[-(f/.v->0)/coef]}]],{f,rels},{v,params}]][[2]];
  If[choices==={},Break[]];
  rule=Last[First[MinimalBy[First[choices],First]]];
  params=DeleteCases[params,First[rule]];
  rels=DeleteCases[Numerator[Together[#/.rule]]& /@ rels,0];
  cur=Factor[Numerator[Together[cur/.rule]]];
  If[cur===0,Return[0]];
  candidate=Times@@Complement[profileFactors[cur],known];
  If[LeafCount[candidate]<LeafCount[best],best=candidate]];
 best];

profileCompactChart[chart_, coords_, limit_, ansatzCoords_: Automatic, flowInvariants_: {}, resolveCases_: True] := Module[
 {units, clean, eqs = chart["Equations"], choices, defs = {}, inline = {}, kept = {}, pivot,
  val, coef, constTerm, vars, rel = chart["Relation"], flow = chart["Flow"], cases, guard,
  short, rule, promotedGuards = {}, tierPenalty, ansSet, invSet, scaleDefs = {}, scaleEq,
  xVar, cLead, cConst, sqRhs, newUnits, newGuard, origGuard = chart["Guard"]},
 ansSet = If[ansatzCoords === Automatic, coords, ansatzCoords];
 invSet = flowInvariants;
 units = profileFactors[chart["Nonzero"]];
 clean[p_] := If[p === 0, 0, Times @@ Complement[profileFactors[p], units]];
 short[x_] := First@MinimalBy[{Factor[x], Cancel[x], x}, LeafCount];
 tierPenalty[x_] := Which[
  MemberQ[ansSet, x], 0,
  MemberQ[invSet, x], 100,
  MemberQ[coords, x], 50,
  True, 500];

 (* Stage 1a: Exact linear elimination for Tier 1 (Ansatz) and Tier 2 (Flow Invariants) ONLY,
    with forced-nonzero unit promotion so ODE parameters are not prematurely inverted. *)
 runLinearPass[allowODEParams_] := While[True,
  eqs = DeleteDuplicates[DeleteCases[clean /@ eqs, 0]];
  If[contradictoryBranchQ[eqs], Break[]];
  choices = Reap[Do[
    vars = Variables[e];
    Do[If[Exponent[e, x] === 1 && (allowODEParams || MemberQ[ansSet, x] || MemberQ[invSet, x] || MemberQ[coords, x]),
     coef = Coefficient[e, x];
     Which[
      (* Standard unit pivot *)
      clean[coef] === 1,
       (* Do not invert a pure quadratic scale equation c_ode * x_ans^2 + d == 0 for c_ode *)
       If[!(allowODEParams && !MemberQ[coords, x] && Length[vars] === 2 &&
          AnyTrue[DeleteCases[vars, x], MemberQ[ansSet, #] && Exponent[e, #] === 2 && Coefficient[e, #, 1] === 0 &]),
        val = short[-(e /. x -> 0)/coef];
        Sow[{tierPenalty[x] + LeafCount[val], x -> val, {}}]],
      (* Forced-nonzero promotion: c*x + d == 0 with clean[d] == 1 forces c != 0! *)
      (MemberQ[ansSet, x] || MemberQ[invSet, x]) && PolynomialQ[coef, Variables[coef]],
       constTerm = Expand[e /. x -> 0];
       If[constTerm =!= 0 && clean[constTerm] === 1,
        newUnits = Complement[profileFactors[coef], units];
        If[newUnits =!= {},
         val = short[-constTerm/coef];
         Sow[{tierPenalty[x] + LeafCount[val] + 2, x -> val, newUnits}]]]]],
     {x, vars}], {e, eqs}]][[2]];
  If[choices === {}, Break[]];
  {pivot, newUnits} = Rest[First@MinimalBy[First[choices], First]];
  If[newUnits =!= {},
   units = DeleteDuplicates[Join[units, newUnits]];
   promotedGuards = DeleteDuplicates[Join[promotedGuards, newUnits]]];
  AppendTo[defs, pivot];
  (* The pivot denominator is a unit on the guard + promotedGuards. *)
  eqs = Numerator[Together[# /. pivot]] & /@ eqs];

 runLinearPass[False];

 (* Stage 2: Pure quadratic scale reduction for remaining ansatz amplitudes (e.g. nu*B^2 + 6 == 0, delta*B^2 + 2 == 0)
    BEFORE any ODE-parameter linear eliminations, so nu/delta stay as given ODE parameters! *)
 eqs = DeleteDuplicates[DeleteCases[clean /@ eqs, 0]];
 If[!contradictoryBranchQ[eqs],
  Do[
   scaleEq = SelectFirst[eqs, Function[e,
     PolynomialQ[e, x] && Exponent[e, x] === 2 && Coefficient[e, x, 1] === 0 &&
     With[{c2 = Coefficient[e, x, 2], c0 = Coefficient[e, x, 0]},
       c2 =!= 0 && c0 =!= 0 && (clean[c2] === 1 || clean[c0] === 1)]], None];
   If[scaleEq =!= None,
    cLead = Coefficient[scaleEq, x, 2]; cConst = Coefficient[scaleEq, x, 0];
    If[clean[cLead] =!= 1 && clean[cConst] === 1,
     newUnits = Complement[profileFactors[cLead], units];
     units = DeleteDuplicates[Join[units, newUnits]];
     promotedGuards = DeleteDuplicates[Join[promotedGuards, newUnits]]];
    sqRhs = short[-cConst / cLead];
    AppendTo[scaleDefs, {x, sqRhs, scaleEq}];
    defs = (First[#] -> short[reduceModSquare[Last[#], x, sqRhs]]) & /@ defs;
    eqs = DeleteDuplicates[DeleteCases[Map[Function[e,
      If[e === scaleEq, scaleEq, reduceEqModSquare[e, x, sqRhs, clean]]], eqs], 0]]],
   {x, ansSet}]];

 (* Stage 1c: Now run linear eliminations including Tier 3 (ODE compatibility relations like alpha=..., c0=..., c1=...) *)
 runLinearPass[True];
 If[scaleDefs =!= {},
  Do[
   defs = (First[#] -> short[reduceModSquare[Last[#], sd[[1]], sd[[2]]]]) & /@ defs;
   eqs = DeleteDuplicates[DeleteCases[Map[Function[e,
     If[e === sd[[3]], sd[[3]], reduceEqModSquare[e, sd[[1]], sd[[2]], clean]]], eqs], 0]],
   {sd, scaleDefs}]];

 eqs = Select[eqs, Function[e, !AnyTrue[DeleteCases[eqs, e], Function[g, NumberQ[Denominator[Cancel[e/g]]]]]]];
 cases = profileCases[eqs, units, 0, resolveCases];

 (* Back-substitute inline values (small definitions used directly in profile) *)
 Do[
  val = short[Last[d] /. inline];
  If[scaleDefs =!= {},
   Do[val = short[reduceModSquare[val, sd[[1]], sd[[2]]]], {sd, scaleDefs}]];
  rule = First[d] -> val;
  If[!FreeQ[rel, First[d]] && MemberQ[coords, First[d]] && LeafCount[val] <= limit,
   AppendTo[inline, rule],
   AppendTo[kept, rule]],
  {d, Reverse[defs]}];

 newGuard = origGuard && And @@ (# != 0 & /@ promotedGuards);
 guard = newGuard /. inline;
 (* Clean trivial redundant numeric inequalities like 120 != 0 *)
 guard = Simplify[guard, TimeConstraint -> 0.05];

 (* Back-compress Tier-3 ODE parameter definitions and large case equations using
    already-defined ansatz/invariant symbols (e.g. A, B, K) when exact and strictly shorter. *)
 Module[{origEqs = chart["Equations"], ansRules, applyAllModScale, definedSyms,
   commonEqs, commonSubs, applyCommon, canElim, nonZeroCheck, tautological = {},
   rawNonzeroFactors, zeroRegime = True, flowVars, hVar, rhsMod, subRule,
   newKept, alt, altVal, checkDiff, newCases, rawCandidate, rawMod, eqMod, ratio,
   odeOnlyRules, preModEqs, keptMap, invCheckVars, redEq},
  applyAllModScale[expr_] := Fold[reduceModSquare[#1, #2[[1]], #2[[2]]] &, expr, scaleDefs];
  (* 1. Common-case reduction of Definitions (e.g. sigma^2 == 16 => G = sigma^2/192 -> 1/12;
        beta*sigma == 0 => C_0 = -sigma(1+mu) + beta*sigma*(...) -> -sigma(1+mu)). *)
  commonEqs = If[cases =!= {} && AllTrue[cases, ListQ],
    Fold[Intersection, cases], {}];
  If[commonEqs =!= {},
   applyCommon[expr_] := Module[{cur = expr, num, den, e, vList, v, k, rhs, trial},
     num = Numerator[Together[cur]]; den = Denominator[Together[cur]];
     Do[
      e = Expand[ce];
      vList = Variables[e];
      Which[
       (* Monomial equality like beta*sigma == 0 -> replace expanded multiples by 0 *)
       Length[vList] >= 1 && Head[e] =!= Plus && !NumericQ[e],
        If[PolynomialQ[Expand[num], vList],
         trial = Quiet[PolynomialReduce[Expand[num], {e}, vList][[2]]];
         If[LeafCount[short[trial / den]] < LeafCount[cur],
          cur = short[trial / den]]],
       (* Pure power equality like sigma^2 - 16 == 0 *)
       Length[vList] === 1 && Exponent[e, First[vList]] >= 2 &&
        Length[DeleteCases[CoefficientList[e, First[vList]], 0]] === 2,
        v = First[vList]; k = Exponent[e, v];
        rhs = -(e /. v -> 0) / Coefficient[e, v, k];
        If[PolynomialQ[Expand[num], v],
         trial = Quiet[PolynomialReduce[Expand[num], {v^k - rhs}, {v}][[2]]];
         If[LeafCount[short[trial / den]] < LeafCount[cur],
          cur = short[trial / den]]]],
      {ce, commonEqs}];
     cur];
   kept = (First[#] -> applyCommon[Last[#]]) & /@ kept];

  preModEqs = DeleteDuplicates[DeleteCases[
    Map[Function[e, Module[{t = e /. inline},
      If[scaleDefs =!= {}, Fold[reduceEqModSquare[#1, #2[[1]], #2[[2]], clean] &, t, scaleDefs], clean[Numerator[Together[t]]]]]],
      origEqs], 0]];

  (* 2. Back-compress Tier-3 ODE parameter definitions and large case equations against
        minimal linear combinations of pre-substitution equations (keeping A, B, K intact!)
        whenever strictly shorter and verified identically equivalent modulo kept + scaleDefs. *)
  Module[{subPre, augPre, buildPairs, elimPairs, lhsVar, candList},
   (* Clean common nonzero unit factors like B from preModEqs *)
   subPre = DeleteDuplicates[DeleteCases[clean /@ preModEqs, 0]];
   (* Build exact pairwise linear eliminations: given e1, e2 and a shared linear variable v
      (like mu, sigma, c0, alpha, K), cancel v between e1 and e2 -> smaller ideal element! *)
   Clear[elimPairs];
   elimPairs[pool_List, varsToElim_List] := Module[{res = {}, c1, c2, v, red},
     Do[
      Do[
       With[{e1 = pool[[i]], e2 = pool[[j]]},
        Do[
         If[PolynomialQ[e1, v] && PolynomialQ[e2, v] &&
            Exponent[e1, v] === 1 && Exponent[e2, v] === 1,
          c1 = Coefficient[e1, v]; c2 = Coefficient[e2, v];
          If[c1 =!= 0 && c2 =!= 0,
           red = clean[Numerator[Together[c2 e1 - c1 e2]]];
           If[red =!= 0 && LeafCount[red] <= Max[LeafCount[e1], LeafCount[e2]] + 24,
            AppendTo[res, Factor[red]]]]],
         {v, varsToElim}]],
       {j, i + 1, Length[pool]}],
      {i, Length[pool]}];
     DeleteDuplicates[res]];
   (* Two levels of exact linear elimination of auxiliary/ODE variables (excluding already-defined ansatz syms
      and target variable) captures combinations like eq[4] + K*eq[2], eq[4] - (4/3)*K*eq[2], eq[5] - A*eq[4] - K*eq[3]. *)
   With[{cancelVars = DeleteDuplicates[Join[Complement[Variables[subPre], coords], flowInvariants]]},
    augPre = DeleteDuplicates[Join[subPre, elimPairs[subPre, cancelVars]]];
    If[Length[augPre] <= 45,
     augPre = DeleteDuplicates[Join[augPre, elimPairs[Take[augPre, UpTo[20]],
       Select[cancelVars, !FreeQ[subPre, #] &]]]]]
   ];
   preModEqs = DeleteDuplicates[Join[preModEqs, augPre]]];

  keptMap = Association[kept];
  ansRules = Select[kept, MemberQ[coords, First[#]] &];
  definedSyms = Union[First /@ kept, First /@ inline, First /@ scaleDefs];
  newKept = Map[Function[d,
    Module[{lhs = First[d], rhs = Last[d], best = Last[d], allowedSyms, otherAns},
     If[MemberQ[coords, lhs] || !FreeQ[rhs, lhs], d,
      otherAns = Select[ansRules, FreeQ[Last[#], lhs] &];
      allowedSyms = DeleteDuplicates[Join[First /@ otherAns, First /@ scaleDefs,
        Complement[Variables[origEqs], coords]]];
      Do[
       If[PolynomialQ[e, lhs] && Exponent[e, lhs] === 1 &&
          Complement[Variables[e], Append[allowedSyms, lhs]] === {} &&
          clean[Coefficient[e, lhs]] === 1,
        altVal = short[-(e /. lhs -> 0) / Coefficient[e, lhs]];
        If[LeafCount[altVal] < LeafCount[best] && FreeQ[altVal, lhs],
         With[{subOther = (#[[1]] -> FixedPoint[Function[x, x /. otherAns], #[[2]], 4]) & /@ otherAns},
          checkDiff = applyAllModScale[Quiet[Together[(altVal - rhs) /. subOther]]]];
         If[checkDiff === 0 || (NumericQ[checkDiff] && checkDiff == 0),
          best = altVal]]],
       {e, preModEqs}];
      lhs -> best]]], kept];
  kept = newKept;
  ansRules = Select[kept, MemberQ[coords, First[#]] &];

  (* 3. Back-compress large compatibility case equations using kept ansatz/invariant defs
        when the compact form is algebraically identical modulo scaleDefs + units. *)
  newCases = Map[Function[branch,
    Map[Function[eq,
      Module[{best = eq, eqClean, subAns, allowedSyms, rMod, qRatio},
       If[LeafCount[eq] < 20, eq,
        eqClean = applyAllModScale[eq];
        allowedSyms = DeleteDuplicates[Join[First /@ ansRules, First /@ scaleDefs,
          Complement[Variables[origEqs], coords]]];
        Do[
         If[Complement[Variables[raw], allowedSyms] === {},
          alt = Factor[raw];
          If[LeafCount[alt] < LeafCount[best],
           subAns = (#[[1]] -> FixedPoint[Function[x, x /. ansRules], #[[2]], 4]) & /@ ansRules;
           rMod = applyAllModScale[Quiet[Numerator[Together[raw /. subAns]]]];
           If[rMod =!= 0 && FreeQ[rMod, Indeterminate | _DirectedInfinity],
            qRatio = Quiet[Cancel[eqClean / rMod]];
            With[{numQ = Numerator[qRatio], denQ = Denominator[qRatio]},
             If[qRatio =!= 0 && FreeQ[qRatio, Indeterminate | _DirectedInfinity] &&
                (NumericQ[numQ] || AllTrue[profileFactors[numQ], MemberQ[units, #] &]) &&
                (NumericQ[denQ] || AllTrue[profileFactors[denQ], MemberQ[units, #] &]),
              best = alt]]]]],
         {raw, preModEqs}];
        best]]], branch]], cases];
  cases = newCases;

  (* 4. Strip tautological nonzero factors (e.g. B != 0 when B^2 = -6/nu and nu != 0). *)
  nonZeroCheck[expr_] := Module[{num, fs},
    num = Numerator[Together[expr]];
    If[NumericQ[num] && TrueQ[num != 0], Return[True]];
    fs = profileFactors[num];
    fs =!= {} && AllTrue[fs, MemberQ[units, #] &]];
  tautological = First /@ Select[scaleDefs, nonZeroCheck[#[[2]]] &];
  rawNonzeroFactors = profileFactors[Numerator[Cancel[chart["Nonzero"] /. inline]]];
  rawNonzeroFactors = DeleteDuplicates[Join[
    Select[rawNonzeroFactors, !MemberQ[tautological, #] &],
    Select[promotedGuards, !MemberQ[tautological, #] &]]];
  If[tautological =!= {},
   guard = Simplify[guard /. Thread[(# != 0 & /@ tautological) -> True], TimeConstraint -> 0.05]];

  (* 5. Detect unreachable K == 0 regime on Riccati charts. *)
  If[chart["Type"] === "Riccati",
   hVar = SelectFirst[flowInvariants, !FreeQ[flow, #] &, None];
   If[hVar =!= None && cases =!= {},
    zeroRegime = AnyTrue[cases, Function[branch,
      Module[{sub = DeleteCases[clean /@ (Numerator[Together[applyAllModScale[# /. hVar -> 0]]] & /@ branch), 0],
        gZero = guard /. hVar -> 0},
       !contradictoryBranchQ[sub] &&
       TrueQ[Quiet[TimeConstrained[
         Reduce[And @@ (# == 0 & /@ sub) && gZero, DeleteDuplicates[Join[Variables[sub], Variables[gZero]]], Complexes] =!= False,
         0.15, True]]]
      ]]]]];

  <|"Type" -> chart["Type"],
    "ChartID" -> Lookup[chart, "ChartID", chart["Type"]],
    "Degree" -> Lookup[chart, "Degree", None],
    "Profile" -> (rel /. inline),
    "Flow" -> (flow /. inline),
    "Guard" -> guard,
    "NonzeroFactors" -> rawNonzeroFactors,
    "TautologicalNonzero" -> tautological,
    "PromotedNonzero" -> promotedGuards,
    "ZeroRegimeReachable" -> zeroRegime,
    "ScaleRelations" -> ((#[[1]]^2 == #[[2]]) & /@ scaleDefs),
    "Definitions" -> kept,
    "Inline" -> inline,
    "Cases" -> cases,
    "Condition" -> (guard && And @@ (Equal @@@ Join[inline, kept]) &&
      If[cases === {}, False, Or @@ (Function[es, And @@ (# == 0 & /@ es)] /@ cases)])|>
 ]
];

profileDisplayCases[ch_,coords_]:=Module[{sc,units,compact},
 sc=({First[#][[1]],Last[#]}& /@ ch["ScaleRelations"]);
 If[sc==={},Return[ch["Cases"]]];
 units=Union[ch["NonzeroFactors"],ch["TautologicalNonzero"]];
 compact[e_]:=If[LeafCount[e]<20,e,TimeConstrained[
   First@MinimalBy[profileFactorOnDefinitions[e,ch["Definitions"],sc,coords,units,#]& /@
     Prepend[Complement[constantSymbols[e],coords],None],LeafCount],1,e]];
 Map[compact,ch["Cases"],{2}]];

Options[ProfilePresentation] = {"ProjectionTimeLimit" -> 30, "ODECoordinates" -> False, "InlineSize" -> 5, "ResolveCases" -> True};
ProfilePresentation[u_Association, OptionsPattern[]] := Module[
 {n = OptionValue["InlineSize"], resolve = TrueQ[OptionValue["ResolveCases"]],
  ansCoords, flowInvs},
 If[!MatchQ[OptionValue["ProjectionTimeLimit"],Infinity|_?Positive],Return[Failure["InvalidProjectionTimeLimit",<||>]]];
 If[!IntegerQ[n] || n < 0 || !AllTrue[{"Coordinates", "Charts", "Equilibrium"}, KeyExistsQ[u, #] &],
  Return[Failure["InvalidPresentation", <||>]]];
 If[TrueQ[OptionValue["ODECoordinates"]],Return[<|"Branches"->Flatten[odeChartBranches[#,u,OptionValue["ProjectionTimeLimit"]]& /@ u["Charts"],1],"Equilibrium"->u["Equilibrium"],"EquilibriumGuard"->Lookup[u,"EquilibriumGuard",True]|>]];
 ansCoords = Lookup[u, "AnsatzCoordinates", Automatic];
 flowInvs = Lookup[u, "FlowInvariants", {}];
 <|"Charts" -> Map[Function[src,With[{compact=profileCompactChart[src,u["Coordinates"],n,ansCoords,flowInvs,resolve]},
    With[{display=Append[compact,"Cases"->profileDisplayCases[compact,u["Coordinates"]]]},If[OptionValue["ODECoordinates"]==="Both",Append[display,"ODEBranches"->odeChartBranches[src,u,OptionValue["ProjectionTimeLimit"]]],display]]]],u["Charts"]],
   "Equilibrium" -> u["Equilibrium"],
   "EquilibriumGuard" -> Lookup[u, "EquilibriumGuard", True],
   "RiccatiSign" -> Lookup[u, "RiccatiSign", -1],
   "States" -> u["States"]|>
];

(* Source variants use zero-based indices, as in the result renderer. *)
ProfileSourceGroups[sources_Association] := Module[{group, groups},
 group[src_] := Module[{v = src["Variants"], dest = src["Destinations"], sets},
   If[!ListQ[v] || !ListQ[dest] || !AllTrue[v, MatchQ[#, {__Integer}] &] ||
      Sort[Flatten[v]] =!= Range[0, Length[dest] - 1] || !AllTrue[dest, StringQ],
      Return[Failure["IncompleteProvenance", <||>]]];
   sets = Sort[DeleteDuplicates[dest[[# + 1]]]] & /@ v;
   Map[Function[set, <|"Forms" -> set, "Alternatives" -> Flatten[Position[sets, set, {1}]]|>], DeleteDuplicates[sets]]];
 groups = Map[group, sources];
 If[AnyTrue[Values[groups], FailureQ], Failure["IncompleteProvenance", <||>], groups]];
