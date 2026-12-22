lie[e_, states_List, field_List] := Expand[Total[MapThread[D[e, #1] #2 &, {states, field}]]];

totalDerivative[e_, states_List, field_List, z_] := Expand[D[e, z] + lie[e, states, field]];

substituteJets[e_, target_, z_, value_, deriv_] := Module[{orders, jets, rules},
 orders = DeleteDuplicates[Cases[e, Derivative[k_Integer][h_][arg_] /; h === Head[target] && arg === z :> k, {0, Infinity}]];
 jets = NestList[deriv, value, Max[Prepend[orders, 0]]];
 rules = Join[Table[Derivative[k][Head[target]][z] -> jets[[k + 1]], {k, orders}], {target -> value}];
 e /. rules
];

certifiedNonzeroLeadingQ[c_, assumptions_] :=
 (NumberQ[c] && TrueQ[c != 0]) ||
  (c =!= 0 && assumptions =!= True &&
   TrueQ[Quiet[TimeConstrained[Simplify[c != 0, assumptions], 0.2, False]]]);

exponentialModeChart[p_, q_, g_, w_, z_, n_] := Module[
 {jets, slots, expr, coeffs, rem, lam, charPoly, relTest},
 jets = Table[If[k == 0, w, Derivative[k][Head[w]][z]], {k, 0, n}];
 slots = Table[Unique["linJet"], {n + 1}];
 expr = Expand[g /. Thread[jets -> slots]];
 If[!PolynomialQ[expr, slots], Return[None]];
 coeffs = Coefficient[expr, #] & /@ slots;
 rem = Expand[expr - coeffs . slots];
 If[rem =!= 0 || !FreeQ[coeffs, Alternatives @@ slots] || !FreeQ[coeffs, z], Return[None]];
 lam = Unique["expRate"];
 charPoly = Sum[coeffs[[k + 1]] lam^k, {k, 0, n}];
 relTest = Quiet[substituteJets[p["Relation"], w, z, q, Function[e, Expand[lam q D[e, q]]]]];
 If[FreeQ[relTest, q] || !FreeQ[relTest, _DirectedInfinity | Indeterminate], Return[None]];
 <|"ID" -> "flow", "Component" -> "ExponentialMode", "States" -> {q}, "Field" -> {lam q},
   "Value" -> q, "Constraints" -> {}, "MonicRelations" -> {},
   "ParameterEquations" -> {charPoly == 0}, "WitnessVariables" -> {lam}, "Parameters" -> {lam}|>
];

auxiliaryCharts[p_] := Module[{a = p["AuxiliaryInput"], z = p["Variable"], w = p["AuxiliaryTarget"],
  q, v, g, gRat, gNum, gDen, slope, c, cRatio, rest, poly, states, field, value, constraints, orders, n, jets, rules, highest, expChart, baseCharts},
 If[KeyExistsQ[a, "States"],
   {states, field, value} = Lookup[a, {"States", "Field", "Value"}];
   constraints = residual /@ Lookup[a, "Constraints", {}];
   If[!ListQ[states] || states === {} || !AllTrue[states, MatchQ[#, _Symbol] &] ||
      !DuplicateFreeQ[states] || !ListQ[field] || Length[field] =!= Length[states] || !ListQ[constraints] ||
      Intersection[states, Join[p["Parameters"], p["Coefficients"], {z, Head[w], Head[p["OriginalTarget"]]}]] =!= {},
     Return[Failure["InvalidFlow", <|"Reason" -> "States must be a nonempty duplicate-free symbol list disjoint from parameters, coefficients, the variable and targets, Field must have the same length, and Constraints must be a list."|>], Module]];
   Return[{<|"ID" -> "flow", "States" -> states, "Field" -> field, "Value" -> value,
     "Constraints" -> constraints, "MonicRelations" -> {}|>,
    <|"ID" -> "equilibria", "States" -> states, "Field" -> ConstantArray[0, Length[states]], "Value" -> value,
     "Constraints" -> Join[constraints, Numerator[Together[#]] & /@ field], "MonicRelations" -> {}|>}, Module]];
 orders = Cases[p["Auxiliary"], Derivative[k_Integer][h_][arg_] /; h === Head[w] && arg === z :> k, {0, Infinity}];
 n = Max[Prepend[orders, 0]];
 If[n > 1,
   highest = Derivative[n][Head[w]][z];
   gRat = Together[p["Auxiliary"]];
   g = Expand[Numerator[gRat]]; gDen = Denominator[gRat];
   c = Coefficient[g, highest]; rest = Expand[g - c highest];
   cRatio = Cancel[c / gDen];
   If[FreeQ[rest, highest] && FreeQ[cRatio, z | Head[w] | _Derivative] && certifiedNonzeroLeadingQ[cRatio, p["Assumptions"]],
     jets = Table[Unique["jet"], {n}];
     rules = Join[{w -> First[jets]}, Table[Derivative[k][Head[w]][z] -> jets[[k + 1]], {k, 1, n - 1}]];
     q = First[jets];
     baseCharts = {
       <|"ID" -> "flow", "States" -> jets, "Field" -> Join[Rest[jets], {Together[-rest/c /. rules]}],
         "Value" -> q, "Constraints" -> {}, "MonicRelations" -> {}|>,
       <|"ID" -> "equilibria", "States" -> {q}, "Field" -> {0}, "Value" -> q,
         "Constraints" -> {(rest /. Join[Table[Derivative[k][Head[w]][z] -> 0, {k, 1, n - 1}], {w -> q}])},
         "MonicRelations" -> {}|>};
     expChart = If[NumberQ[gDen], exponentialModeChart[p, Unique["q"], g, w, z, n], None];
     Return[If[AssociationQ[expChart], Insert[baseCharts, expChart, 2], baseCharts], Module],
     Return[Failure["UnsupportedAuxiliary", <|"Reason" -> "Higher-order auxiliary equations require a nonzero leading coefficient (numeric or certified by Assumptions).", "Residual" -> g|>], Module]]];
 q = Unique["q"]; v = Unique["v"]; slope = w /. h_[arg_] :> Derivative[1][h][arg];
 gRat = Together[p["Auxiliary"] /. {slope -> v, w -> q}];
 gNum = Expand[Numerator[gRat]]; gDen = Expand[Denominator[gRat]];
 If[!FreeQ[{gNum, gDen}, z | Head[w] | _Derivative] || !PolynomialQ[gNum, {q, v}] || !PolynomialQ[gDen, {q, v}],
   Return[Failure["UnsupportedAuxiliary", <|"Reason" -> "The auxiliary equation must be rational in the target and its first derivative.", "Residual" -> gRat|>], Module]];
 c = Coefficient[gNum, v, 1]; rest = Expand[gNum - c v];
 cRatio = Cancel[c / gDen];
 If[c =!= 0 && FreeQ[rest, v] && FreeQ[c, v] && FreeQ[gDen, v] &&
    (certifiedNonzeroLeadingQ[cRatio, p["Assumptions"]] ||
     (PolynomialQ[c, q] && PolynomialQ[gDen, q] && FreeQ[cRatio, q] && certifiedNonzeroLeadingQ[cRatio, p["Assumptions"]])),
   field = Together[-rest / c];
   Return[{<|"ID" -> "flow", "States" -> {q}, "Field" -> {field},
     "Value" -> q, "Constraints" -> {}, "MonicRelations" -> {}|>,
    <|"ID" -> "equilibria", "States" -> {q}, "Field" -> {0}, "Value" -> q,
     "Constraints" -> {Numerator[field]}, "MonicRelations" -> {}|>}, Module]];
 c = Coefficient[gNum, v, 2]; rest = Expand[gNum - c v^2];
 cRatio = Cancel[c / gDen];
 If[c =!= 0 && FreeQ[rest, v] && FreeQ[c, v] && FreeQ[gDen, v] &&
    certifiedNonzeroLeadingQ[cRatio, p["Assumptions"]],
   poly = Together[-rest / c];
   Return[{
     <|"ID" -> "squared-flow", "States" -> {q, v}, "Field" -> {v, Together[D[poly, q]/2]},
       "Value" -> q, "Constraints" -> {Numerator[Together[v^2 - poly]]},
       "MonicRelations" -> {{v^2 - poly, v}}|>,
     <|"ID" -> "equilibria", "States" -> {q}, "Field" -> {0}, "Value" -> q,
       "Constraints" -> {Numerator[poly]}, "MonicRelations" -> {}|>}, Module]];
 Failure["UnsupportedAuxiliary", <|"Reason" -> "Use a rational/polynomial flow or a normalized squared slope (with nonzero leading coefficient numeric or certified by Assumptions).", "Residual" -> gRat|>]
];

CompileProblem[p_Association] := Block[{$Assumptions = True}, Module[{charts, compiled},
 If[Lookup[p, "Object", None] =!= "PolynomialSEMProblem" ||
    !AllTrue[{"AuxiliaryInput", "Variable", "AuxiliaryTarget", "Auxiliary", "Parameters", "Coefficients", "Original", "OriginalTarget", "Relation"}, KeyExistsQ[p, #] &] ||
    !AssociationQ[p["AuxiliaryInput"]],
  Return[Failure["InvalidProblem", <|"Reason" -> "Expected a PolynomialSEMProblem association with complete problem keys."|>], Module]];
 charts = auxiliaryCharts[p]; If[FailureQ[charts], Return[charts, Module]];
 compiled = compileChart[p, #] & /@ charts;
 If[AnyTrue[compiled, FailureQ], Return[firstFailure[compiled], Module]];
 <|"Object" -> "CompiledPolynomialSEM", "Problem" -> p, "Charts" -> Flatten[semComponents/@compiled,1]|>]];
CompileProblem[___] := Failure["InvalidProblem", <|"Reason" -> "CompileProblem requires a PolynomialSEMProblem association."|>];

compileChart[p_, chart_] := Module[{z = p["Variable"], w = p["AuxiliaryTarget"], states = chart["States"],
  field = chart["Field"], deriv, relation, raw, vars, expressions, parameterSymbols,domains,
  autonomy = Lookup[p, "Autonomy", "Autonomous"]},
 deriv[e_] := totalDerivative[e, states, field, z];
 relation = substituteJets[p["Relation"], w, z, chart["Value"], deriv];
 raw = substituteJets[p["Original"], p["OriginalTarget"], z, relation, deriv];
 expressions = Join[field, chart["Constraints"], {chart["Value"], relation, raw}];
 If[!FreeQ[expressions, Head[w] | Head[p["OriginalTarget"]] | _Derivative],
   Return[Failure["UnsupportedExpression", <|"Reason" -> "Expected polynomial expressions in the declared auxiliary states."|>], Module]];
 If[autonomy === "Autonomous" && !FreeQ[expressions, z],
   Return[Failure["UnsupportedExpression", <|"Reason" -> "Explicit variable coefficients require Autonomy -> \"ExplicitVariable\"."|>], Module]];
 If[autonomy === "ExplicitVariable" && !FreeQ[expressions, Head[w] | Head[p["OriginalTarget"]] | _Derivative],
   Return[Failure["UnsupportedExpression", <|"Reason" -> "Variable coefficients are supported only after all target derivatives have been eliminated."|>], Module]];
 parameterSymbols = DeleteCases[
   Complement[Union[constantSymbols[expressions], p["Parameters"], p["Coefficients"]], states], z];
 vars = Join[states, parameterSymbols, If[autonomy === "ExplicitVariable", {z}, {}]];
 If[!AllTrue[expressions, polynomialQ[Numerator[Together[#]],vars]&&polynomialQ[Denominator[Together[#]],vars]&],
   Return[Failure["NonPolynomialInput", <|"Reason" -> "Numerators and denominators must be polynomial in the chart states and parameters.", "Expressions" -> expressions|>], Module]];
 domains = substituteJets[substituteJets[Lookup[p, "InputDenominators", {}], p["OriginalTarget"], z, relation, deriv], w, z, chart["Value"], deriv];
 domains = DeleteDuplicates[Join[domains,
   Denominator[Together[#]] & /@ Join[field, chart["Constraints"], {chart["Value"]}],
   {Denominator[Together[relation]], Denominator[Together[raw]]}]];
 Join[chart, <|"Object" -> "PolynomialFlowChart", "Problem" -> p, "Relation" -> Together[relation],
   "Residual" -> Together[raw],"DomainFactors"->domains,"Parameters" -> parameterSymbols,
   "Autonomy" -> autonomy|>]
];
