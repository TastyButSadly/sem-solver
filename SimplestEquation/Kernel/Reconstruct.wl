(* Reconstruction of auxiliary solutions.
   This module owns the candidate builders and the registry that maps a
   compiled chart to an auxiliary-solution family.  Verification stays in
   Solutions.wl. *)

(* y'=A y^2+B y+C is the projectivization of v'=M v,
   M={{B/2,C},{-A,-B/2}}, M^2=(B^2/4-A C) IdentityMatrix[2].
   Both projective charts and both discriminant cases are retained. *)
quadraticFundamentalPair[delta_, z_, zero_] := If[zero, {1, z},
 {Cosh[Sqrt[delta] z], Sinh[Sqrt[delta] z]/Sqrt[delta]}];

quadraticSolutionFraction[{a_, b_, c_}, {k_, l_}, {h_, s_}] :=
 {k h + s (b k/2 + c l), l h + s (-a k - b l/2)};

quadraticCandidates[p_, component_: None, disjoint_: False] := Module[
 {chart, q, v, field, a, b, c, delta, k, z, guard, pair, numerator, denominator, answer = {}, modes},
 Which[
  AssociationQ[component] && component["ID"] === "squared-flow" &&
   Exponent[First[component["Constraints"]], Last[component["States"]]] === 1,
   {q, v} = component["States"]; field = Expand[v - First[component["Constraints"]]],
  AssociationQ[component] && component["ID"] === "flow" && Length[component["States"]] === 1,
   q = First[component["States"]]; field = First[component["Field"]],
  True,
   chart = SelectFirst[auxiliaryCharts[p], #["ID"] === "flow" && Length[#["States"]] === 1 &,
     Missing["NotScalar"]];
   If[MissingQ[chart], Return[{}, Module]];
   q = First[chart["States"]]; field = First[chart["Field"]]];
 If[!PolynomialQ[field, q] || Exponent[field, q] > 2, Return[{}, Module]];
 {a, b, c} = Coefficient[field, q, #] & /@ {2, 1, 0};
 delta = Together[b^2/4 - a c]; z = p["Variable"];
 k = Unique["integration"]; modes = {{"Zero", delta == 0}, {"Nonzero", delta != 0}};
 Do[
  guard = mode[[2]]; If[guard === False, Continue[]];
  pair = quadraticFundamentalPair[delta, z, First[mode] === "Zero"];
  Do[
   {numerator, denominator} = quadraticSolutionFraction[{a, b, c},
      If[chart === "Finite", {k, 1}, If[disjoint, {1, 0}, {1, k}]], pair];
   If[denominator === 0, Continue[]];
   AppendTo[answer, <|"Formula" -> Together[numerator/denominator],
     "Conditions" -> (guard && If[chart === "Reciprocal", If[disjoint, a != 0, k != 0 || a != 0], True] &&
       If[p["Domain"] === Reals && !(disjoint && chart === "Reciprocal"), Element[k, Reals], True]),
     "Method" -> "QuadraticLinearization", "InitialChart" -> chart,
     "Constants" -> If[disjoint && chart === "Reciprocal", {}, {k}]|>],
   {chart, {"Finite", "Reciprocal"}}],
  {mode, modes}];
 answer
];

(* Bernoulli flow q'=a q+b q^k, k>=3.
   Nonzero a: q = root * (C Exp[a(1-k)z] - b/a)^(1/(1-k)) over all (k-1)-th roots of unity (or real signed branches).
   a=0:       q = root * ((1-k) b (z+C))^(1/(1-k)).
   Also supports linear PolynomialSquare components of squared flows. *)
bernoulliRootMultipliers[m_Integer, domain_] := Which[
 domain === Reals && EvenQ[m], {1, -1},
 domain === Reals, {1},
 m === 2, {1, -1},
 m === 3, {1, (-1 + I Sqrt[3])/2, (-1 - I Sqrt[3])/2},
 m === 4, {1, -1, I, -I},
 True, Table[Simplify[Exp[2 Pi I j / m]], {j, 0, m - 1}]
];

bernoulliCandidates[p_, component_: None] := Module[
 {chart, q, v, field, exponents, k, m, a, b, z, integration, domain, roots, intCond, answer = {}},
 Which[
  AssociationQ[component] && component["ID"] === "squared-flow" &&
   Exponent[First[component["Constraints"]], Last[component["States"]]] === 1,
   {q, v} = component["States"]; field = Expand[v - First[component["Constraints"]]],
  AssociationQ[component] && component["ID"] === "flow" && Length[component["States"]] === 1,
   q = First[component["States"]]; field = First[component["Field"]],
  True,
   chart = SelectFirst[auxiliaryCharts[p], #["ID"] === "flow" && Length[#["States"]] === 1 &,
     Missing["NotScalar"]];
   If[MissingQ[chart], Return[{}, Module]];
   q = First[chart["States"]]; field = First[chart["Field"]]];
 If[!PolynomialQ[field, q], Return[{}, Module]];
 exponents = DeleteCases[First /@ CoefficientRules[Expand[field], q], {0 ..}];
 If[exponents === {}, Return[{}, Module]];
 Which[
  MatchQ[Sort[exponents], {{k_Integer /; k >= 3}}],
   k = First[First[exponents]]; a = 0; b = Coefficient[field, q, k],
  MatchQ[Sort[exponents], {{1}, {k_Integer /; k >= 3}}],
   k = First[Last[Sort[exponents]]]; a = Coefficient[field, q, 1]; b = Coefficient[field, q, k],
  True, Return[{}, Module]];
 If[PossibleZeroQ[a] && PossibleZeroQ[b], Return[{}, Module]];
 m = k - 1; z = p["Variable"]; domain = Lookup[p, "Domain", Complexes];
 roots = bernoulliRootMultipliers[m, domain];
 If[!TrueQ[a == 0] && !TrueQ[b == 0],
  Do[
   integration = Unique["integration"];
   intCond = If[domain === Reals, Element[integration, Reals], True];
   AppendTo[answer, <|"Formula" ->
      root (integration Exp[a (1 - k) z] - b/a)^(1/(1 - k)),
     "Conditions" -> (a != 0 && b != 0 && intCond), "Method" -> "Bernoulli",
     "InitialChart" -> "Bernoulli", "Constants" -> {integration}|>],
   {root, roots}];
  If[domain === Reals && OddQ[m],
   integration = Unique["integration"];
   AppendTo[answer, <|"Formula" ->
      -(integration Exp[a (1 - k) z] + b/a)^(1/(1 - k)),
     "Conditions" -> (a != 0 && b != 0 && Element[integration, Reals]), "Method" -> "Bernoulli",
     "InitialChart" -> "Bernoulli", "Constants" -> {integration}|>]]];
 If[!TrueQ[a != 0] && !TrueQ[b == 0],
  Do[
   integration = Unique["integration"];
   intCond = If[domain === Reals, Element[integration, Reals], True];
   AppendTo[answer, <|"Formula" -> root ((1 - k) b (z + integration))^(1/(1 - k)),
     "Conditions" -> (a == 0 && b != 0 && intCond), "Method" -> "Bernoulli",
     "InitialChart" -> "Bernoulli", "Constants" -> {integration}|>],
   {root, roots}];
  If[domain === Reals && OddQ[m],
   integration = Unique["integration"];
   AppendTo[answer, <|"Formula" -> -((k - 1) b (z + integration))^(1/(1 - k)),
     "Conditions" -> (a == 0 && b != 0 && Element[integration, Reals]), "Method" -> "Bernoulli",
     "InitialChart" -> "Bernoulli", "Constants" -> {integration}|>]]];
 If[!TrueQ[b != 0],
  integration = Unique["integration"];
  intCond = If[domain === Reals, Element[integration, Reals], True];
  AppendTo[answer, <|"Formula" -> integration Exp[a z],
    "Conditions" -> (b == 0 && intCond), "Method" -> "Bernoulli", "InitialChart" -> "Bernoulli",
    "Constants" -> {integration}|>]];
 answer
];

(* The monic Weierstrass identity applies for all invariants, including zero discriminant.
   https://mathworld.wolfram.com/WeierstrassEllipticFunction.html *)
ellipticReduce[e_] := Module[{pairs, atoms, rules, value, numerator, denominator},
 If[e === True || e === False, Return[e, Module]];
 If[MatchQ[e, _Equal], Return[ellipticReduce[Subtract @@ List @@ e], Module]];
 pairs = DeleteDuplicates[Cases[e, (WeierstrassP | WeierstrassPPrime)[arg_, invariants : {_, _}] :> {arg, invariants}, {0, Infinity}]];
 If[pairs === {}, Return[e, Module]];
 atoms = Table[{Unique["wp"], Unique["wpPrime"]}, {Length[pairs]}];
 rules = Flatten[MapThread[{WeierstrassP[First[#1], Last[#1]] -> First[#2],
    WeierstrassPPrime[First[#1], Last[#1]] -> Last[#2]} &, {pairs, atoms}]];
 value = Together[e /. rules]; numerator = Expand[Numerator[value]]; denominator = Denominator[value];
 Do[numerator = PolynomialRemainder[numerator,
   atoms[[k, 2]]^2 - 4 atoms[[k, 1]]^3 + pairs[[k, 2, 1]] atoms[[k, 1]] + pairs[[k, 2, 2]], atoms[[k, 2]]], {k, Length[pairs]}];
 (numerator/denominator) /. (Reverse /@ rules)
];

(* Cardano uses one cube root and its paired value to fix their product.
   The depressed monomial case also covers the triple root. *)
cubicRadical[p_, q_, phase_] := Module[{u, monomial},
 monomial = phase (-q)^(1/3);
 If[TrueQ[p == 0], Return[monomial]];
 u = phase (-q/2 + Sqrt[(q/2)^2 + (p/3)^3])^(1/3);
 If[TrueQ[p != 0], Return[u - p/(3 u)]];
 Piecewise[{{monomial, p == 0}}, u - p/(3 u)]
];

(* Coefficients are in ascending order. The leading coefficient must be
   nonzero. Signs enumerate factors and then the two roots of each factor. *)
auxiliaryRadicals[coefficients_List] /; Length[coefficients] > 2 && First[coefficients] === 0 :=
 Prepend[auxiliaryRadicals[Rest[coefficients]], 0];
auxiliaryRadicals[{d_, c_, b_, a_}] /; d =!= 0 := Module[{p, q},
 p = Factor[c/a - b^2/(3 a^2)];
 q = Factor[d/a - b c/(3 a^2) + 2 b^3/(27 a^3)];
 (-b/(3 a) + cubicRadical[p, q, #] &) /@ {1, (-1 + I Sqrt[3])/2, (-1 - I Sqrt[3])/2}
];
auxiliaryRadicals[{e_, d_, c_, b_, a_}] /; e =!= 0 := Module[{p, q, r, m, s, biquadratic, general},
 p = Factor[c/a - 3 b^2/(8 a^2)];
 q = Factor[d/a - b c/(2 a^2) + b^3/(8 a^3)];
 r = Factor[e/a - b d/(4 a^2) + b^2 c/(16 a^3) - 3 b^4/(256 a^4)];
 biquadratic[sign_, side_] := side Sqrt[(-p + sign Sqrt[p^2 - 4 r])/2];
 If[!TrueQ[q == 0],
  m = cubicRadical[Factor[-p^2/3 - 4 r], Factor[-2 p^3/27 + 8 p r/3 - q^2], 1] - 2 p/3;
  s = Sqrt[m];
  general[sign_, side_] := (sign s + side Sqrt[-2 p - m - 2 sign q/s])/2];
 Flatten[Table[-b/(4 a) + Which[
   TrueQ[q == 0], biquadratic[sign, side],
   TrueQ[q != 0], general[sign, side],
   True, Piecewise[{{biquadratic[sign, side], q == 0}}, general[sign, side]]],
  {sign, {1, -1}}, {side, {1, -1}}]]
];
auxiliaryRadicals[{c_, b_, a_}] /; c =!= 0 := ((-b + # Sqrt[b^2 - 4 a c])/(2 a) &) /@ {1, -1};
auxiliaryRadicals[{b_, a_}] := {-b/a};

(* A numeric Root may have been selected before verification. Identify its
   radical by exact equality rather than assuming the two orderings agree. *)
numericAuxiliaryRadical[root_] := Module[{x, coefficients, candidates, position},
 If[!NumericQ[root], Return[root]];
 coefficients = CoefficientList[root[[1]][x], x];
 If[!Between[Length[coefficients], {2, 5}], Return[root]];
 candidates = auxiliaryRadicals[coefficients];
 position = With[{value = RootReduce[root]}, FirstPosition[RootReduce[candidates], Verbatim[value], None, {1}]];
 If[position === None, root, Extract[candidates, position]]
];

(* Apply Biermann–Weierstrass at the regular point t=0 of the reciprocal
   flow t=1/q. Its two initial slopes are the two residues at infinity.
   The same formula works on the square locus, where both signs matter. *)
quarticPoleCandidates[{e_, d_, c_, b_, a_}, z_, guard_, realShift_: False] := Module[
 {g2, g3, shift = Unique["shift"], w, wp, h, numerator, fullGuard},
 g2 = a e - b d/4 + c^2/12;
 g3 = a c e/6 + b c d/48 - a d^2/16 - b^2 e/16 - c^3/216;
 w = WeierstrassP[z - shift, {g2, g3}];
 wp = WeierstrassPPrime[z - shift, {g2, g3}];
 h = w - c/12;
 numerator = 2 h^2 - a e/2;
 fullGuard = If[TrueQ[realShift], guard && Element[shift, Reals], guard];
 Table[<|"Formula" -> numerator/(-sign Sqrt[a] wp + b h/2 + a d/4),
   "Conditions" -> fullGuard, "Method" -> "QuarticWeierstrass", "Constants" -> {shift}|>,
  {sign, {1, -1}}]
];

complexSquaredCandidates[poly_, q_, z_, assumptions_] := Module[
 {a,b,c,d,e,degreeFour,degreeThree,degreeTwo,shift,g2,g3,
  x0,v0,initial,answer={}},
 {a,b,c,d,e}=Coefficient[poly,q,#]& /@ {4,3,2,1,0};
 degreeFour=assumptions && a!=0;
 degreeThree=assumptions && a==0 && b!=0;
 degreeTwo=assumptions && a==0 && b==0;
 If[degreeFour=!=False,
  answer = quarticPoleCandidates[{e,d,c,b,a}, z, degreeFour]];
 If[degreeThree=!=False,
  g2=c^2/12-b d/4;g3=-c^3/216+b c d/48-b^2 e/16;shift=Unique["shift"];
  AppendTo[answer,<|"Formula"->(4 WeierstrassP[z-shift,{g2,g3}]-c/3)/b,
   "Conditions"->degreeThree,"Method"->"CubicWeierstrass","Constants"->{shift}|>]];
 If[degreeTwo=!=False,
  (* The linear equation q''=c q+d/2 conserves (q')^2-P(q).
     Initial data with q'=P'(q)=0 are covered by the equilibrium chart. *)
  x0=Unique["initialValue"];v0=Unique["initialSlope"];
  initial=degreeTwo&&v0^2==c x0^2+d x0+e&&(v0!=0||2 c x0+d!=0);
  If[c=!=0,AppendTo[answer,<|"Formula"->-d/(2 c)+(x0+d/(2 c)) Cosh[Sqrt[c] z]+v0 Sinh[Sqrt[c] z]/Sqrt[c],
   "Conditions"->(initial&&c!=0),"Method"->"SquaredLinearFlow","Constants"->{x0,v0}|>]];
  If[!TrueQ[c!=0],AppendTo[answer,<|"Formula"->x0+v0 z+d z^2/4,
   "Conditions"->(initial&&c==0),"Method"->"SquaredLinearFlow","Constants"->{x0,v0}|>]]];
 answer
];

(* Real squared-slope reconstruction for deg(P) <= 4:
   - deg == 4, a > 0: real reciprocal pole formula (works even with no real roots, e.g. 1 + q^4).
   - deg == 4, a < 0: real simple roots exist whenever P(q) > 0 somewhere on R.
   - deg == 3: WeierstrassP with real shift.
   - deg <= 2: real linear second-order flow (Cosh/Sinh or parabola). *)
realSquaredCandidates[poly_, q_, z_, assumptions_] := Module[
 {a, b, c, d, e, deg4Pos, deg4Neg, deg3, deg2, shift, g2, g3, x0, v0, initial,
  roots, root, d1, d2, d3, d4, answer = {}},
 {a, b, c, d, e} = Coefficient[poly, q, #] & /@ {4, 3, 2, 1, 0};
 deg4Pos = Quiet[Simplify[assumptions && a > 0, TimeConstraint -> 0.1]];
 deg4Neg = Quiet[Simplify[assumptions && a < 0, TimeConstraint -> 0.1]];
 deg3 = Quiet[Simplify[assumptions && a == 0 && b != 0, TimeConstraint -> 0.1]];
 deg2 = Quiet[Simplify[assumptions && a == 0 && b == 0, TimeConstraint -> 0.1]];
 If[deg4Pos =!= False,
  answer = Join[answer, quarticPoleCandidates[{e, d, c, b, a}, z, deg4Pos, True]]];
 If[deg4Neg =!= False,
  roots = Quiet[Solve[poly == 0, q]];
  If[ListQ[roots],
   Do[
    root = q /. rules;
    If[!FreeQ[root, q | _ConditionalExpression], Continue[]];
    If[NumericQ[root] && TrueQ[Abs[Im[N[root]]] > 10^-9], Continue[]];
    {d1, d2, d3, d4} = Table[D[poly, {q, n}] /. q -> root, {n, 1, 4}];
    If[TrueQ[d1 == 0], Continue[]];
    g2 = d2^2/48 - d1 d3/24;
    g3 = -d2^3/1728 + d1 d2 d3/576 - d1^2 d4/384;
    shift = Unique["shift"];
    AppendTo[answer, <|"Formula" -> root + d1/(4 WeierstrassP[z - shift, {g2, g3}] - d2/6),
      "Conditions" -> (deg4Neg && (poly /. q -> root) == 0 && d1 != 0 && Element[shift, Reals]),
      "Method" -> "SimpleRootWeierstrass", "Constants" -> {shift}|>],
    {rules, roots}]]];
 If[deg3 =!= False,
  g2 = c^2/12 - b d/4; g3 = -c^3/216 + b c d/48 - b^2 e/16; shift = Unique["shift"];
  AppendTo[answer, <|"Formula" -> (4 WeierstrassP[z - shift, {g2, g3}] - c/3)/b,
    "Conditions" -> (deg3 && Element[shift, Reals]),
    "Method" -> "CubicWeierstrass", "Constants" -> {shift}|>]];
 If[deg2 =!= False,
  x0 = Unique["initialValue"]; v0 = Unique["initialSlope"];
  initial = deg2 && v0^2 == c x0^2 + d x0 + e && (v0 != 0 || 2 c x0 + d != 0) &&
    Element[x0 | v0, Reals];
  If[c =!= 0, AppendTo[answer, <|"Formula" -> -d/(2 c) + (x0 + d/(2 c)) Cosh[Sqrt[c] z] + v0 Sinh[Sqrt[c] z]/Sqrt[c],
    "Conditions" -> (initial && c != 0), "Method" -> "SquaredLinearFlow", "Constants" -> {x0, v0}|>]];
  If[!TrueQ[c != 0], AppendTo[answer, <|"Formula" -> x0 + v0 z + d z^2/4,
    "Conditions" -> (initial && c == 0), "Method" -> "SquaredLinearFlow", "Constants" -> {x0, v0}|>]]];
 answer
];

ellipticCandidates[p_, component_: None] := Module[
 {chart, q, v, poly, roots, root, d1, d2, d3, d4, g2, g3, shift, expressions = {}, a, b, c, d},
 chart = If[AssociationQ[component] && component["ID"] === "squared-flow", component,
   SelectFirst[auxiliaryCharts[p], #["ID"] === "squared-flow" &, Missing["NotSquared"]]];
 If[MissingQ[chart], Return[{}, Module]];
 {q, v} = chart["States"];
 If[Lookup[chart, "Component", None] === "PolynomialSquare", Return[{}, Module]];
 poly = Together[v^2 - First[First[chart["MonicRelations"]]]];
 If[!PolynomialQ[poly, q] || !FreeQ[poly, v], Return[{}, Module]];
 poly = Expand[poly];
 If[p["Domain"]===Complexes && TrueQ[Lookup[chart,"EquilibriaCovered",False]] &&
   Lookup[chart,"Component",None]==="WholeCurve" && Exponent[poly,q]<=4,
  Return[complexSquaredCandidates[poly,q,p["Variable"],p["Assumptions"]],Module]];
 If[p["Domain"]===Reals && TrueQ[Lookup[chart,"EquilibriaCovered",False]] &&
   Lookup[chart,"Component",None]==="WholeCurve" && Exponent[poly,q]<=4,
  Return[realSquaredCandidates[poly,q,p["Variable"],p["Assumptions"]],Module]];
 (* If poly is an exact polynomial square (e.g. (q - q^3)^2 of degree 6),
    delegate both signed components v = +-sqrt(poly) to registered scalar flow builders. *)
 If[Lookup[chart, "Component", None] === "WholeCurve" && Exponent[poly, q] > 4,
  Module[{fl = FactorList[poly], lead, nonNum, sqRoot, subCharts},
   lead = Times @@ (Power @@@ Select[fl, NumberQ[First[#]] &]);
   nonNum = Select[fl, !NumberQ[First[#]] &];
   If[nonNum =!= {} && AllTrue[nonNum, EvenQ[Last[#]] &],
    sqRoot = Sqrt[lead] * Times @@ ((First[#]^(Last[#]/2)) & /@ nonNum);
    subCharts = Table[Join[chart, <|"Constraints" -> {v - sgn sqRoot}, "MonicRelations" -> {{v - sgn sqRoot, v}}|>], {sgn, {1, -1}}];
    Return[DeleteDuplicatesBy[Flatten[Join[
      (quadraticCandidates[p, #, True] &) /@ subCharts,
      (bernoulliCandidates[p, #] &) /@ subCharts], 1], Lookup[#, {"Formula", "Conditions"}, None] &], Module]]]];
 If[!MemberQ[{3, 4}, Exponent[poly, q]], Return[{}, Module]];
 If[Exponent[poly, q] === 3,
  {a, b, c, d} = Coefficient[poly, q, #] & /@ {3, 2, 1, 0}; shift = Unique["shift"];
  (* The affine change q=(4 WP-b/3)/a gives both q'^2=P(q) and q''=P'(q)/2. *)
  g2 = b^2/12 - a c/4; g3 = -b^3/216 + a b c/48 - a^2 d/16;
  AppendTo[expressions, <|"Formula" -> (4 WeierstrassP[p["Variable"] - shift, {g2, g3}] - b/3)/a,
   "Conditions" -> a != 0, "Method" -> "CubicWeierstrass"|>]];
 roots = Quiet[Solve[poly == 0, q]];
 If[!ListQ[roots], Return[{}, Module]];
 Do[root = q /. rules; If[!FreeQ[root, q] || !FreeQ[root, _ConditionalExpression], Continue[]];
   AppendTo[expressions, <|"Formula" -> root, "Conditions" -> (poly /. q -> root) == 0,
     "Method" -> "EllipticEquilibrium"|>];
   {d1, d2, d3, d4} = Table[D[poly, {q, n}] /. q -> root, {n, 1, 4}];
   If[TrueQ[d1 == 0], Continue[]];
   (* For T=4 WP-d2/6, the Taylor expansion of P(root+d1/T) is
      (d1^2/T^4)(T^3+d2 T^2/2+d1 d3 T/6+d1^2 d4/24).
      The bracket equals 16 WP'^2. Differentiating gives the second flow equation. *)
   g2 = d2^2/48 - d1 d3/24;
   g3 = -d2^3/1728 + d1 d2 d3/576 - d1^2 d4/384;
   shift = Unique["shift"];
   AppendTo[expressions, <|"Formula" -> root + d1/(4 WeierstrassP[p["Variable"] - shift, {g2, g3}] - d2/6),
     "Conditions" -> ((poly /. q -> root) == 0 && d1 != 0), "Method" -> "SimpleRootWeierstrass"|>], {rules, roots}];
 expressions
];

(* Reconstruction registry.  New auxiliary families are added here, not in
   SolveProblem.  Each builder takes (problem, optional chart) and returns a
   list of candidate associations. *)
$semReconstructors = {};
RegisterReconstructor[builder_] := (AppendTo[$semReconstructors, builder]; builder);
(* [1:k] = [1/k:1] for k != 0. Only [1:0] needs a second chart.
   The pole may be removable after applying the ansatz, so retain it. *)
disjointQuadraticCandidates[p_, component_] := quadraticCandidates[p, component, True];
Scan[RegisterReconstructor, {disjointQuadraticCandidates, bernoulliCandidates, ellipticCandidates}];

reconstructAuxiliary[p_, component_: None] :=
 DeleteDuplicatesBy[
  Flatten[Function[builder, builder[p, component]] /@ $semReconstructors, 1],
  Lookup[#, {"Formula", "Conditions"}, None] &];

(* Linear equations reconstructed by DSolve may change form when characteristic
   roots coincide. Return explicit parameter specializations so that those
   branches are reconstructed separately under their own conditions. *)
linearRepeatedRootBranches[p_, record_] := Module[
 {rules, special, target, z, order, jets, slots, expression, coefficients, residual,
  lambda, polynomial, discriminant, factors, parameters, branches = {}, variable,
  solved, extra, combined, condition},
 rules = Lookup[record, "Rules", {}];
 special = Join[p, AssociationMap[(p[#] /. rules) &, problemRuleKeys]];
 target = special["AuxiliaryTarget"]; z = special["Variable"];
 If[MissingQ[special["Auxiliary"]], Return[{}, Module]];
 order = Max[Prepend[Cases[special["Auxiliary"],
   HoldPattern[Derivative[n_Integer][h_][arg_]] /; h === Head[target] && arg === z :> n,
   Infinity], 0]];
 If[order < 2 || order > 3, Return[{}, Module]];
 jets = Table[If[k == 0, target, D[target, {z, k}]], {k, 0, order}];
 slots = Table[Unique["linearJet"], {order + 1}];
 expression = Expand[special["Auxiliary"] /. Thread[jets -> slots]];
 If[!PolynomialQ[expression, slots], Return[{}, Module]];
 coefficients = Coefficient[expression, #] & /@ slots;
 residual = Expand[expression - coefficients . slots];
 If[residual =!= 0 || !FreeQ[coefficients, Alternatives @@ slots] || !FreeQ[coefficients, z],
   Return[{}, Module]];
 lambda = Unique["spectral"];
 polynomial = Sum[coefficients[[k + 1]] lambda^k, {k, 0, order}];
 discriminant = Factor[Discriminant[polynomial, lambda]];
 If[NumberQ[discriminant] || TrueQ[discriminant == 0], Return[{}, Module]];
 factors = First /@ Rest[FactorList[Numerator[Together[discriminant]]]];
 parameters = Intersection[constantSymbols[discriminant], p["Parameters"]];
 Do[
  variable = SelectFirst[parameters, PolynomialQ[factor, #] && Exponent[factor, #] == 1 &,
    Missing["NoLinearParameter"]];
  If[MissingQ[variable], Continue[]];
  solved = Quiet[TimeConstrained[Solve[factor == 0, variable], 2, $TimedOut]];
  If[!ListQ[solved], Continue[]];
  Do[
   extra = solution;
   If[!MatchQ[extra, {_Rule}] || !FreeQ[extra, _ConditionalExpression | _Root], Continue[]];
   combined = Join[rules, extra];
   combined = (First[#] -> FixedPoint[(# /. combined) &, Last[#], Length[combined] + 1] &) /@ combined;
   condition = record["Condition"] && (And @@ (Equal @@@ extra));
   AppendTo[branches, <|"Condition" -> condition, "Rules" -> combined|>],
   {solution, solved}],
  {factor, factors}];
 DeleteDuplicatesBy[branches, Lookup[#, {"Condition", "Rules"}] &]
];
