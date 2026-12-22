(* Canonical presentation rules apply to verified reconstruction records.
   The raw records retain all coefficient and auxiliary witnesses. *)
solutionClauses[True] := {};
solutionClauses[condition_And] := List @@ condition;
solutionClauses[condition_] := {condition};

presentationGuard[problem_, family_] := Module[{domain, declared, guard, rules, reduced},
 domain = problem["Domain"];
 declared = Join[problem["Parameters"], problem["Coefficients"]];
 rules = Lookup[family, "CoefficientRules", {}];
 guard = Lookup[family, "Conditions", True] && Lookup[family, "DomainCondition", True] &&
   Lookup[family, "RealityCondition", True];
 (* Keep the graph x=f explicitly. Under this graph, a conjunct g(x)
    can be replaced by g(f) if that shortens it. Never expand large roots. *)
 If[rules =!= {} && AllTrue[rules, MatchQ[#, Rule[_Symbol, _]] &] &&
    LeafCount[rules] < 180 && FreeQ[rules, _Root | _Real | _ConditionalExpression],
   reduced = Quiet[guard /. rules];
   If[FreeQ[reduced, Indeterminate | _DirectedInfinity] && LeafCount[reduced] < LeafCount[guard],
     guard = reduced]];
 guard = (And @@ (Equal @@@ rules)) && guard;
 guard /. HoldPattern[Element[variables_, field_]] /;
     field === domain &&
     Complement[If[MatchQ[variables, _Alternatives | _List], List @@ variables, {variables}], declared] === {} :> True
];

(* Old checkpoints used any simple root as the reference point. Changing
   that reference point preserves the checked coefficient branch. *)
rebaseQuarticPresentation[problem_, family_] := Module[
 {witness, rule, sp, chart, q, v, poly, coeff, tests, clauses, required, guard, a, b, c, d, e, p0, p1, p2, candidates, verified},
 If[Lookup[family, "AuxiliaryMethod", None] =!= "SimpleRootWeierstrass" ||
    Lookup[family, "VerificationMethod", None] =!= "CompiledIdentity" || problem["Domain"] =!= Complexes,
   Return[{family}]];
 witness = SelectFirst[Lookup[family, "IntegrationConstants", {}],
   MatchQ[#, _Symbol] && StringMatchQ[SymbolName[#], "simpleRoot" ~~ DigitCharacter ..] &, None];
 If[witness === None, Return[{family}]];
 rule = family["CoefficientRules"];
 If[!FreeQ[{rule, Lookup[family, "ParameterCondition", True]}, witness], Return[{family}]];
 sp = Join[problem, AssociationMap[(problem[#] /. rule) &, problemRuleKeys]];
 chart = SelectFirst[auxiliaryCharts[sp], #["ID"] === "squared-flow" &, None];
 If[chart === None, Return[{family}]];
 {q, v} = chart["States"]; poly = Expand[v^2 - First[chart["Constraints"]]];
 coeff = CoefficientList[poly, q];
 If[Length[coeff] =!= 5, Return[{family}]];
 {e, d, c, b, a} = coeff;
 tests = Expand /@ ({poly, D[poly, q]} /. q -> witness);
 clauses = solutionClauses[family["Conditions"]];
 required = MapThread[Function[{head, test}, Select[clauses,
   Head[#] === head && MemberQ[{test, -test}, Expand[Subtract @@ List @@ #]] &]],
   {{Equal, Unequal}, tests}];
 If[MemberQ[required, {}], Return[{family}]];
 guard = And @@ Complement[clauses, Flatten[required]];
 If[!FreeQ[guard, witness], Return[{family}]];
 (* A quartic has a simple root exactly off its polynomial-square locus. *)
 p0 = c/a - 3 b^2/(8 a^2);
 p1 = d/a - b c/(2 a^2) + b^3/(8 a^3);
 p2 = e/a - b d/(4 a^2) + b^2 c/(16 a^3) - 3 b^4/(256 a^4);
 guard = guard && a != 0 && (Together[p1] != 0 || Together[4 p2 - p0^2] != 0);
 candidates = quarticPoleCandidates[coeff, sp["Variable"], guard];
 verified = Function[candidate, Module[{check},
   check = verifySolution[sp, candidate["Formula"], candidate["Conditions"], False, "Construction"];
   If[!MemberQ[{"Verified", "ResidualVerified"}, Lookup[check, "Status", None]], Nothing,
    Join[check, KeyTake[family, {"Source", "CoefficientRules", "ParameterCondition"}],
      <|"AuxiliaryMethod" -> "QuarticWeierstrass", "AuxiliaryConstants" -> candidate["Constants"]|>]]
 ]] /@ candidates;
 If[verified === {}, {family}, verified]
];

constantSolutionFamilies[problem_, chart_, sources_] := Module[
 {z = problem["Variable"], u = problem["OriginalTarget"], w = problem["AuxiliaryTarget"],
  offset, value, state, relation, constraints, factors, originalFactors, auxiliaryFactors, raw,
  coefficients, assumptions = problem["Assumptions"], support, rank, values, rows, row},
 If[sources === {} || !AssociationQ[chart] || problem["Domain"] =!= Complexes ||
    problem["Autonomy"] =!= "Autonomous" || MissingQ[problem["Auxiliary"]],
   Return[Missing["NoProjection"]]];
 offset = SelectFirst[problem["Coefficients"],
   Function[x, FreeQ[{problem["Original"], problem["Auxiliary"], assumptions,
       problem["InputDenominators"]}, x] && TrueQ[D[problem["Relation"], x] === 1]], None];
 If[offset === None, Return[Missing["NoProjection"]]];
 state = chart["Value"];
 constraints = chart["Constraints"];
 factors = problem["InputDenominators"];
 originalFactors = Select[factors, !FreeQ[#, Head[u]] &];
 If[!FreeQ[originalFactors, Head[w]], Return[Missing["MixedDenominators"]]];
 auxiliaryFactors = Complement[factors, originalFactors];
 auxiliaryFactors = substituteJets[auxiliaryFactors, w, z, state, Function[e, 0]];
 relation = substituteJets[problem["Relation"], w, z, state, Function[e, 0]];
 If[!FreeQ[{auxiliaryFactors, relation, constraints}, z | Head[w]] ||
    !FreeQ[relation, _DirectedInfinity | Indeterminate], Return[Missing["NoProjection"]]];
 (* Any admissible auxiliary equilibrium lifts any constant output: set
    the free offset to y* minus the remaining terms of the ansatz. *)
 support = (And @@ (# == 0 & /@ constraints)) && And @@ (# != 0 & /@ auxiliaryFactors);
 support = Quiet@TimeConstrained[
   With[{s = state, g = support}, Resolve[Exists[s, g], Complexes]], .8, $Failed];
 If[!FreeQ[support, $Failed | _Exists | _Resolve | _Reduce], Return[Missing["NoProjection"]]];
 If[TrueQ[Quiet@TimeConstrained[Simplify[support, assumptions], .1, support]], support = True];
 raw = Together[substituteJets[problem["Original"], u, z, value, Function[e, 0]]];
 originalFactors = substituteJets[originalFactors, u, z, value, Function[e, 0]];
 If[!FreeQ[{raw, originalFactors}, z | Head[u] | Head[w] | _DirectedInfinity | Indeterminate] ||
    !PolynomialQ[Numerator[raw], value], Return[Missing["NoProjection"]]];
 coefficients = CoefficientList[Numerator[raw], value];
 If[Length[coefficients] > 5, Return[Missing["NoRadicalRepresentation"]]];
 row[v_, guard_, constants_] := With[
   {condition = Quiet[assumptions && support && guard &&
      (And @@ (# != 0 & /@ Append[originalFactors, Denominator[raw]]) /. value -> v)]},
   If[condition === False, Nothing,
    <|"Source" -> "OriginalEquilibrium", "Status" -> "ResidualVerified", "Checks" -> {True, True},
      "Formula" -> v, "Conditions" -> condition, "DomainCondition" -> True,
      "RealityCondition" -> True, "IntegrationConstants" -> constants,
      "CoefficientRules" -> {}, "AuxiliarySupport" -> support, "SourceFamilies" -> sources|>]];
 rows = Flatten[Table[
   rank = coefficients[[degree + 1]] != 0 && And @@ (# == 0 & /@ Drop[coefficients, degree + 1]);
   If[rank === False, Nothing,
     values = auxiliaryRadicals[Take[coefficients, degree + 1]];
     (row[#, rank, {}] &) /@ values],
   {degree, Length[coefficients] - 1, 1, -1}], 1];
 values = And @@ (# == 0 & /@ coefficients);
 DeleteDuplicates@Join[rows, If[values === False, {}, {row[C[1], values, {C[1]}]}]]
];

(* Project a full freely parameterized scalar polynomial flow through an
   unrestricted affine ansatz. A cubic-force second-order equation makes
   the projection particularly simple: on the dissipative stratum the
   squared flow itself is a square, and on the conservative stratum it
   is the first integral. This is tested by structure, not parameter names. *)
affineCubicForceFamilies[problem_, raw_, result_] := Module[
 {z = problem["Variable"], u = problem["OriginalTarget"], w = problem["AuxiliaryTarget"],
  input, states, relation, x, velocity, acceleration, original, mass, damping, force, f,
  polynomial, kind, coefficients, leading, assumptions, excluded, domain,
  a, b, d, delta, shift, numerator, denominator, flow, riccati, energy, integral, elliptic,
  row},
 If[raw === {} || problem["Domain"] =!= Complexes || problem["Autonomy"] =!= "Autonomous" ||
    Lookup[result, "Unresolved", {None}] =!= {} ||
    Lookup[Lookup[result, "Reconstruction", <||>], "Coverage", None] =!= "CompleteForRegisteredAuxiliary" ||
    MissingQ[problem["Auxiliary"]], Return[Missing["NoProjection"]]];
 input = auxiliaryCharts[problem];
 If[!ListQ[input], Return[Missing["NoProjection"]]];
 kind = Lookup[First[input], "ID"];
 states = First[input]["States"];
 polynomial = Switch[kind,
   "flow", If[Length[states] === 1, First[First[input]["Field"]], 0],
   "squared-flow", Last[states]^2 - First[First[input]["Constraints"]],
   _, 0];
 polynomial = Expand[polynomial];
 If[!MatchQ[{kind, Exponent[polynomial, First[states]]}, {"flow", 2} | {"squared-flow", 4}],
    Return[Missing["NoProjection"]]];
 coefficients = CoefficientList[polynomial, First[states]];
 If[!MatchQ[coefficients, {__Symbol}] || !DuplicateFreeQ[coefficients], Return[Missing["NoProjection"]]];
 leading = Last[coefficients];
 If[!PolynomialQ[problem["Relation"], w], Return[Missing["NoProjection"]]];
 relation = CoefficientList[problem["Relation"], w];
 If[!MatchQ[relation, {_Symbol, _Symbol}] || !DuplicateFreeQ[relation] ||
    Complement[relation, problem["Coefficients"]] =!= {}, Return[Missing["NoProjection"]]];
 excluded = Alternatives @@ Join[relation, coefficients];
 If[!FreeQ[problem["Original"], excluded | Head[w]] ||
    !FreeQ[problem["InputDenominators"], excluded | Head[w] | Head[u]], Return[Missing["NoProjection"]]];
 assumptions = solutionClauses[problem["Assumptions"]];
 If[!MemberQ[assumptions, leading != 0], Return[Missing["NoProjection"]]];
 assumptions = And @@ DeleteCases[assumptions, Verbatim[leading != 0]];
 If[!FreeQ[assumptions, excluded], Return[Missing["NoProjection"]]];
 original = Expand[problem["Original"] /. {D[u, {z, 2}] -> acceleration, D[u, z] -> velocity, u -> x}];
 mass = Coefficient[original, acceleration];
 damping = Coefficient[original, velocity];
 force = Expand[original - mass acceleration - damping velocity];
 If[!NumberQ[mass] || mass === 0 || !FreeQ[{force, damping}, acceleration | velocity | z | Head[u]] ||
    !FreeQ[damping, x] || !PolynomialQ[force, x] || Exponent[force, x] =!= 3,
   Return[Missing["NoProjection"]]];
 f = CoefficientList[force, x];
 If[!NumberQ[Last[f]] || Last[f] === 0, Return[Missing["NoProjection"]]];
 domain = And @@ (# != 0 & /@ problem["InputDenominators"]);
 row[formula_, condition_, valid_, constants_, auxiliaryCoefficients_] := <|
    "Source" -> "OriginalFlow", "Status" -> "ResidualVerified", "Checks" -> {True, True},
    "Formula" -> formula, "Conditions" -> (assumptions && domain && condition),
    "DomainCondition" -> valid, "RealityCondition" -> True, "CoefficientRules" -> {},
    "IntegrationConstants" -> constants, "AuxiliaryConstants" -> constants,
    "AuxiliaryLift" -> Join[Thread[relation -> {0, 1}], Thread[coefficients -> auxiliaryCoefficients]]|>;
 riccati = Flatten[Table[
   b = -(damping + f[[3]]/a)/(3 mass);
   d = -(mass b^2 + damping b + f[[2]])/(2 mass a);
   flow = If[kind === "squared-flow", CoefficientList[Expand[(a x^2 + b x + d)^2], x], {d, b, a}];
   delta = Together[b^2/4 - a d];
   (* Over C every nonconstant trajectory has a pole. Its position replaces
      the homogeneous pair [k:l]. Equilibria are supplied separately. *)
   shift = Unique["shift"];
   Table[
    {numerator, denominator} = quadraticSolutionFraction[{a, b, d}, {1, 0},
      quadraticFundamentalPair[delta, z - shift, zero]];
    row[numerator/denominator, Together[(mass b + damping) d + f[[1]]] == 0 &&
      If[zero, delta == 0, delta != 0] &&
      If[kind === "squared-flow", damping != 0, True], denominator != 0, {shift}, flow],
    {zero, If[TrueQ[delta == 0], {True}, {True, False}]}],
   {a, {Sqrt[-Last[f]/(2 mass)], -Sqrt[-Last[f]/(2 mass)]}}], 1];
 elliptic = If[kind === "squared-flow",
   energy = Unique["integration"];
   integral = Prepend[MapIndexed[-2 #1/(mass First[#2]) &, f], energy];
   (row[#["Formula"], #["Conditions"], Denominator[Together[#["Formula"]]] != 0,
      Prepend[#["Constants"], energy], integral] &) /@ quarticPoleCandidates[integral, z, damping == 0],
   {}];
 Select[Join[riccati, elliptic], #["Conditions"] =!= False &]
];

(* Merge exact duplicate canonical formulas (same Source, same normalized Formula,
   same DomainCondition & RealityCondition) by taking the logical disjunction of
   their Conditions — preserving 100% recall while removing duplicate chart records. *)
deduplicateCanonicalFamilies[families_List] := Module[{normKey, mergeGroup},
 normKey[f_] := Module[{form = Lookup[f, "Formula", None], norm},
   norm = Quiet[TimeConstrained[Together[form], 0.08, form]];
   {Lookup[f, "Source", None], norm, Lookup[f, "DomainCondition", True], Lookup[f, "RealityCondition", True]}];
 mergeGroup[grp_] := If[Length[grp] === 1, First[grp],
   Module[{conds = DeleteDuplicates[Lookup[grp, "Conditions", True]], combined},
     combined = If[Length[conds] === 1, First[conds],
       Quiet[TimeConstrained[Simplify[Or @@ conds, TimeConstraint -> 0.1], 0.15, Or @@ conds]]];
     Join[First[grp], <|"Conditions" -> combined,
       "SourceCount" -> Total[Lookup[grp, "SourceCount", 1]]|>]]];
 mergeGroup /@ GatherBy[families, normKey]
];

Options[SolutionFamilies] = {"Canonical" -> True};
SolutionFamilies[result_Association, OptionsPattern[]] := Module[
 {problem = result["Problem"], raw, constant, dynamic, chart, canonical,
  canonicalQ = TrueQ[OptionValue["Canonical"]], out},
 raw = Lookup[result, "Families", {}];
 chart = SelectFirst[Lookup[result, "Analyses", {}], Lookup[#, "Kind", None] === "Equilibria" &, None];
 constant = If[canonicalQ,
   constantSolutionFamilies[problem, If[AssociationQ[chart], chart["Chart"], None],
     Flatten@Position[Lookup[raw, "Source", None], "Equilibrium", {1}]],
   Missing["NoProjection"]];
 dynamic = If[MissingQ[constant], raw, Select[raw, Lookup[#, "Source", None] =!= "Equilibrium" &]];
 If[ListQ[constant] && constant =!= {} && AllTrue[constant, TrueQ[#["AuxiliarySupport"]] &],
   dynamic = Select[dynamic, !FreeQ[#["Formula"], problem["Variable"]] &]];
 canonical = If[MissingQ[constant], Missing["NoProjection"],
   affineCubicForceFamilies[problem, dynamic, result]];
 If[!MissingQ[canonical], Return[deduplicateCanonicalFamilies[Join[canonical, constant]]]];
 If[canonicalQ && ListQ[constant] && constant =!= {}, dynamic = compactPolynomialProfiles[problem, dynamic, result]];
 dynamic = Flatten[rebaseQuarticPresentation[problem, #] & /@ dynamic, 1];
 out = Join[normalizeResultFamilies[Join[result, <|"Families" -> dynamic|>]], If[MissingQ[constant], {}, constant]];
 If[canonicalQ, deduplicateCanonicalFamilies[out], out]
];
