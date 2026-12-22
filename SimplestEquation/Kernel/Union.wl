(* Exact union of autonomous profile charts over C.
   Supports arbitrary extra ODE parameter assumptions, Riccati (Kudryashov Q'=K-Q^2
   or Q'=Q^2+H), Bernoulli (Q'=K Q - Q^d), Weierstrass Cubic (polynomial, Riemann-Roch,
   logarithmic), and Quartic flows, with unique ChartIDs and explicit variable tiers. *)

Options[ProfileUnion] = {"RiccatiSign" -> -1};

unionInput[p_] := Module[{q, v, w = p["AuxiliaryTarget"], z = p["Variable"], a, r, c, k, d, m, kind, den,
  lead, restAssump, freeAux, polyLead},
 If[p["Autonomy"] =!= "Autonomous" || p["Domain"] =!= Complexes || MissingQ[p["Auxiliary"]] ||
    KeyExistsQ[p["AuxiliaryInput"], "States"], Return[$Failed]];
 a = Expand[p["Auxiliary"] /. {D[w, z] -> v, w -> q}];
 m = Exponent[a, v]; d = Exponent[a, q];
 If[!PolynomialQ[a, {q, v}] || !MemberQ[{1, 2}, m] || !NumberQ[Coefficient[a, v, m]] || Coefficient[a, v, m] === 0,
  Return[$Failed]];
 polyLead = Coefficient[a, v, m];
 k = CoefficientList[Expand[v^m - a / polyLead], q];
 If[!FreeQ[k, v], Return[$Failed]];
 lead = Last[k];
 (* Allow either a free nonzero symbol leading coefficient or a nonzero numeric leading coefficient
    (e.g. centered/normalized inputs like w' == K - w^2 or (w')^2 == 4 w^3 - g w - j). *)
 restAssump = If[MatchQ[lead, _Symbol],
   If[!TrueQ[Quiet[TimeConstrained[Simplify[lead != 0, p["Assumptions"]], 0.15, False]]], Return[$Failed]];
   stripLeadingGuard[p["Assumptions"], lead],
   If[NumberQ[lead] && TrueQ[lead != 0], p["Assumptions"], Return[$Failed]]];
 freeAux = DeleteCases[k, _?NumberQ];
 (* Check supported auxiliary degrees: Riccati (1,2), Bernoulli (1,d>=3), Cubic (2,3), Quartic (2,4) *)
 Which[
  MemberQ[{{1, 2}, {2, 3}, {2, 4}}, {m, d}],
   (* Require all non-leading or free coefficients to be unconstrained symbols, allowing already-depressed zeros. *)
   If[!AllTrue[freeAux, MatchQ[#, _Symbol] &] || !DuplicateFreeQ[freeAux], Return[$Failed]];
   If[!((MatchQ[k, {__Symbol}] ||
        (m === 1 && d === 2 && MatchQ[k, {_Symbol, 0, _?NumberQ | _Symbol}]) ||
        (m === 2 && d === 3 && MatchQ[k, {_Symbol, _Symbol, 0, _?NumberQ | _Symbol}]) ||
        (m === 2 && d === 4 && MatchQ[k, {_Symbol, _Symbol, _Symbol, 0, _?NumberQ | _Symbol}]))),
     Return[$Failed]],
  m === 1 && d >= 3 && MatchQ[k, {0, _Symbol | 0, 0 ..., _Symbol | _?NumberQ}],
   If[!AllTrue[freeAux, MatchQ[#, _Symbol] &] || !DuplicateFreeQ[freeAux], Return[$Failed]],
  True,
   Return[$Failed]];
 r = p["Relation"] /. {D[w, z] -> v, w -> q}; c = p["Coefficients"];
 kind = Which[
  PolynomialQ[r, q] && FreeQ[r, v] && CoefficientList[r, q] === c, "Polynomial",
  m === 2 && d === 3 && Length[c] === 2 && Together[r - c[[1]] - c[[2]] v/q] === 0, "Log",
  m === 2 && d === 3 && Length[c] === 3 && Expand[r - c . {1, q, v}] === 0, "Mixed",
  True, Return[$Failed]];
 den = DeleteCases[p["InputDenominators"], _?NumberQ];
 If[Length[c] < 2 || !DuplicateFreeQ[Join[freeAux, c]] ||
    !FreeQ[{p["Original"], restAssump}, Alternatives @@ Join[freeAux, c]] ||
    (den =!= {} && !(kind === "Log" && Union[den] === {w} && !FreeQ[r, v])),
  Return[$Failed]];
 <|"FlowOrder" -> m, "AuxDegree" -> d, "Kind" -> kind, "AnsatzDegree" -> Length[c] - 1,
   "ODEAssumptions" -> restAssump|>
];

ProfileUnion[ps : {__Association}, OptionsPattern[]] := Module[
 {p = First[ps], input, degree, relation, z, u, ode, q, v, x, co, h, d, e, f, g, j, b,
  make, charts = {}, i, ric, quart, cub, log, mix, eq, ricSign = OptionValue["RiccatiSign"],
  odeAssump, bernoulliSpecs, odeParams, ricFlow, invList, ansList},
 input = unionInput /@ ps;
 If[MemberQ[input, $Failed] || !SameQ @@ (Lookup[#, {"Original", "OriginalTarget", "Variable"}] & /@ ps),
  Return[Failure["IncompatibleInputs", <||>]]];
 odeAssump = DeleteDuplicates[Lookup[input, "ODEAssumptions"]];
 If[Length[odeAssump] > 1, Return[Failure["IncompatibleAssumptions", <||>]]];
 odeAssump = First[odeAssump];
 {z, u, ode} = Lookup[p, {"Variable", "OriginalTarget", "Original"}];
 If[!NumberQ[Denominator[Together[ode]]],
  Return[Failure["NonPolynomialTarget", <||>]]];
 odeParams = DeleteCases[Complement[constantSymbols[{ode, odeAssump}], {z, Head[u]}], _?NumberQ];
 degree[m0_, n0_] := Max[Prepend[Cases[input, KeyValuePattern[{"FlowOrder" -> m0, "AuxDegree" -> n0, "Kind" -> "Polynomial", "AnsatzDegree" -> l_}] :> l], 0]];
 {ric, quart, cub} = {degree[1, 2], degree[2, 4], degree[2, 3]};
 log = AnyTrue[input, #["AuxDegree"] === 3 && #["Kind"] === "Log" &];
 mix = AnyTrue[input, #["AuxDegree"] === 3 && #["Kind"] === "Mixed" &];
 bernoulliSpecs = DeleteDuplicates[Cases[input, KeyValuePattern[{"FlowOrder" -> 1, "AuxDegree" -> bd_ /; bd >= 3, "AnsatzDegree" -> ad_}] :> {bd, ad}]];
 If[cub > 1, Return[Failure["UnsupportedCubicRelation", <||>]]];
 co = Table[Unique["amp"], {Max[Prepend[Last /@ bernoulliSpecs, Max[ric, quart, 1]]] + 1}];
 {q, v, x, h, d, e, f, g, j, b} = Unique /@ {"state", "slope", "value", "energy", "quad", "linear", "base", "inv", "third", "weight"};
 ricFlow = If[ricSign === -1, h - q^2, q^2 + h];
 make[label_, degTag_, a_, r_, nz_, square_: True] := Module[
  {deriv, rem, terms, vars, gb, slack, extraGuard, fullGuard},
  deriv[t_] := If[square, PolynomialRemainder[Expand[v D[t, q] + D[a, q] D[t, v]/2], v^2 - a, v], Expand[a D[t, q]]];
  rem = Numerator[Together[substituteJets[ode, u, z, r, deriv]]];
  If[square, rem = PolynomialRemainder[rem, v^2 - a, v]];
  terms = DeleteCases[Last /@ CoefficientRules[Expand[rem], {q, v}], 0];
  vars = constantSymbols[{terms, nz}];
  gb = Quiet@TimeConstrained[GroebnerBasis[Append[terms, slack nz - 1], Prepend[vars, slack],
      MonomialOrder -> DegreeReverseLexicographic], 0.85, $Failed];
  If[gb === {1}, Return[Null]];
  extraGuard = If[MemberQ[{"Quartic", "Odd"}, label], e != 0 || 4 f != d^2, True];
  fullGuard = Simplify[odeAssump && nz != 0 && extraGuard];
  If[fullGuard === False, Return[Null]];
  AppendTo[charts, <|"Type" -> label, "Degree" -> degTag,
    "ChartID" -> label <> "-" <> ToString[degTag],
    "Flow" -> a, "Squared" -> square, "Relation" -> r,
    "Nonzero" -> nz, "Equations" -> (Factor /@ terms),
    "Domain" -> If[label === "Log", q != 0, True],
    "Guard" -> fullGuard|>]];
 Do[
  relation = Take[co, i + 1] . Table[q^l, {l, 0, i}];
  make["Riccati", i, ricFlow, relation, co[[i + 1]], False];
  If[i <= quart,
   If[i === 2,
    make["Cubic", 1, 4 q^3 - g q - j, co[[1]] + co[[3]] q, co[[3]] (g^3 - 27 j^2)];
    make["Quartic", 2, q^4 + d q^2 + e q + f, relation, co[[3]] co[[2]]];
    make["Odd", 2, q^4 + d q^2 + e q + f, relation /. co[[2]] -> 0, co[[3]] e],
    make["Quartic", i, q^4 + d q^2 + e q + f, relation, co[[i + 1]]]]],
  {i, Max[ric, quart]}];
 If[quart < 2 && (cub === 1 || mix), make["Cubic", 1, 4 q^3 - g q - j, co[[1]] + co[[2]] q, co[[2]]]];
 If[mix, make["Mixed", 3, 4 q^3 - g q - j, co[[1]] + co[[2]] q + b v, If[Max[ric, quart] >= 3, b (g^3 - 27 j^2), b]]];
 If[log, make["Log", 1, 4 q^3 + d q^2 + e q + f, co[[1]] + b v/q, If[quart >= 1, b f, b]]];
 Do[
  With[{bd = First[spec], ad = Last[spec]},
   Do[
    relation = Take[co, k + 1] . Table[q^l, {l, 0, k}];
    make["Bernoulli", {bd, k}, h q - q^bd, relation, co[[k + 1]], False],
    {k, 1, ad}]],
  {spec, bernoulliSpecs}];
 eq = substituteJets[ode, u, z, x, Function[t, 0]];
 ansList = Append[co, b];
 invList = {h, d, e, f, g, j};
 <|"Charts" -> charts, "Equilibrium" -> eq, "EquilibriumGuard" -> odeAssump,
   "States" -> {q, v}, "Value" -> x,
   "Coordinates" -> Join[co, {h, d, e, f, g, j, b}],
   "AnsatzCoordinates" -> ansList, "FlowInvariants" -> invList,
   "ODEParameters" -> odeParams, "RiccatiSign" -> ricSign,
   "AmplitudeCount" -> Length[co],
   "Original" -> ode, "Variable" -> z, "Target" -> u|>
];
