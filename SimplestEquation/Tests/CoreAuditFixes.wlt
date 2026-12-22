(* Regression tests covering all core audit fixes, PDE reduction, Aff(1) gauge
   normalization, and Kudryashov-style parameterization. *)

VerificationTest[Module[{u, w, z, a1, p, r, nonConst},
 p = SimplestEquation`CreateProblem[
   <|"Equation" -> (u'[z] - u[z] + u[z]^3 == 0), "Target" -> u[z], "Variable" -> z,
     "Domain" -> Reals, "Assumptions" -> (a1 == 1)|>,
   <|"Equation" -> (w'[z] == w[z] - w[z]^3), "Target" -> w[z]|>,
   <|"Relation" -> a1 w[z], "Coefficients" -> {a1}|>];
 r = SimplestEquation`SolveProblem[p, "TimeLimit" -> 15];
 nonConst = Select[r["Families"], !FreeQ[#["Formula"], z] &];
 {r["Reconstruction"]["Coverage"], Length[nonConst] >= 2,
  AnyTrue[nonConst, TrueQ[Simplify[(#["Formula"] /. First[#["IntegrationConstants"]] -> 1 /. z -> 0) > 0]] &],
  AnyTrue[nonConst, TrueQ[Simplify[(#["Formula"] /. First[#["IntegrationConstants"]] -> 1 /. z -> 0) < 0]] &]}],
 {"CompleteForRegisteredAuxiliary", True, True, True},
 TestID -> "Bernoulli over Reals recovers both positive and negative trajectory branches"]

VerificationTest[Module[{u, q, z, a1, p, r},
 p = SimplestEquation`CreateProblem[
   <|"Equation" -> (u''[z] - 2 u[z]^3 == 0), "Target" -> u[z], "Variable" -> z, "Domain" -> Reals|>,
   <|"Equation" -> (q'[z]^2 == 1 + q[z]^4), "Target" -> q[z]|>,
   <|"Relation" -> a1 q[z], "Coefficients" -> {a1}|>];
 r = SimplestEquation`SolveProblem[p, "TimeLimit" -> 20];
 {r["Status"], r["Unresolved"],
  AllTrue[r["Families"], TrueQ[#["RealityCondition"]] &],
  AnyTrue[r["Families"], !FreeQ[#["Formula"], _WeierstrassP] && FreeQ[#["Formula"], Complex] &]}],
 {"SolutionsFound", {}, True, True},
 TestID -> "Real quartic without real roots (1+q^4) reconstructs purely real Weierstrass families"]

VerificationTest[Module[{u, z, b, ord1},
 b = SimplestEquation`PoleBalance[u[z] u'''[z] - 3 u'[z] u''[z] + u'[z]^2 - u[z]^4 == 0, u[z], z];
 ord1 = SelectFirst[b, #["Order"] === 1 &, Missing[]];
 {AssociationQ[ord1],
  Sort[ord1["ResonanceVariable"] /. ord1["FuchsIndices"]] === {-1, 0, 4},
  AnyTrue[b, #["Order"] === 3/2 &]}],
 {True, True, True},
 TestID -> "PoleBalance recovers sub-leading pole order after exact top-weight cancellation"]

VerificationTest[Module[{u, w, z, k, a1, p, r},
 p = SimplestEquation`CreateProblem[
   <|"Equation" -> (u'[z] - k (1 - u[z]^2) == 0), "Target" -> u[z], "Variable" -> z, "Assumptions" -> (k != 0)|>,
   <|"Equation" -> (k w'[z] == 1 - w[z]^2), "Target" -> w[z]|>,
   <|"Relation" -> a1 w[z], "Coefficients" -> {a1}|>];
 r = SimplestEquation`SolveProblem[p, "TimeLimit" -> 15, "Reconstruct" -> False];
 {r["CoefficientClassification"]["Status"],
  TrueQ[Simplify[First[r["Analyses"]]["Condition"] /. {a1 -> 1, k -> 1}]]}],
 {"CompleteForSelectedAnsatz", True},
 TestID -> "Auxiliary equation with nonzero parameter-scaled leading derivative compiles and solves"]

VerificationTest[Module[{u, q, z, s, a0, a1, p, r},
 p = SimplestEquation`CreateProblem[
   <|"Equation" -> (u'[z] + u[z] - u[z]^2 == 0), "Target" -> u[z], "Variable" -> z|>,
   <|"Target" -> q[z], "States" -> {s}, "Field" -> {(s^2 - 1)/(2 s)}, "Value" -> s|>,
   <|"Relation" -> a0 + a1/q[z]^2, "Coefficients" -> {a0, a1}|>];
 r = SimplestEquation`SolveProblem[p, "TimeLimit" -> 20];
 {r["Status"], r["Unresolved"],
  AnyTrue[r["Analyses"], #["Kind"] === "Equilibria" &],
  AnyTrue[r["Families"], !FreeQ[#["Formula"], z] && #["Checks"] === {True, True} &]}],
 {"SolutionsFound", {}, True, True},
 TestID -> "Single-state rational States/Field auxiliary retains equilibria and reconstructs cleanly"]

VerificationTest[Module[{u, w, z, a1, p, r},
 p = SimplestEquation`CreateProblem[
   <|"Equation" -> (u'[z] - u[z] == 0), "Target" -> u[z], "Variable" -> z|>,
   <|"Equation" -> (w''[z] - w[z] == 0), "Target" -> w[z]|>,
   <|"Relation" -> a1 w[z], "Coefficients" -> {a1}|>];
 r = SimplestEquation`SolveProblem[p, "TimeLimit" -> 15];
 AnyTrue[r["Families"], !FreeQ[#["Formula"], z] && !FreeQ[#["Formula"], a1] && #["Checks"] === {True, True} &]],
 True,
 TestID -> "Second-order linear auxiliary recovers 1-exponential invariant mode"]

VerificationTest[Module[{u, x, t, y, z, q, mu, c0, c1, p0, p1, p2, pde, red, aux, ans, prob, r},
 pde = D[u[x, t], t] + u[x, t] D[u[x, t], x] + D[u[x, t], {x, 3}] - mu D[u[x, t], {x, 2}] == 0;
 red = SimplestEquation`ReducePDE[pde, u[x, t], y[z], "WaveParameters" -> {1, -c0}, "IntegrationConstants" -> {c1}];
 aux = <|"Equation" -> (q'[z] == p0 + p1 q[z] + p2 q[z]^2), "Target" -> q[z]|>;
 ans = SimplestEquation`AutoAnsatz[red, aux];
 prob = SimplestEquation`CreateProblem[Append[red, "Assumptions" -> (p2 != 0)], aux, First[ans]];
 r = SimplestEquation`SolveProblem[prob, "TimeLimit" -> 25, "GaugeNormalize" -> True];
 {red["IntegrationCount"], Length[ans], r["Status"], r["Unresolved"],
  TrueQ[r["GaugeNormalization"]["Normalized"]], Length[r["Families"]] > 0}],
 {1, 1, "SolutionsFound", {}, True, True},
 TestID -> "End-to-end ReducePDE -> AutoAnsatz -> CreateProblem -> GaugeNormalize SolveProblem"]

VerificationTest[Module[{w, z, pAns, lAns, rAns},
 pAns = SimplestEquation`PolynomialAnsatz[{w[z], w'[z]}, 1];
 lAns = SimplestEquation`LaurentAnsatz[w[z], {-1, 1}];
 rAns = SimplestEquation`RationalAnsatz[w[z], {1, 1}];
 {Length[pAns["Coefficients"]], Length[lAns["Coefficients"]], lAns["InputDenominators"] === {w[z]},
  Length[rAns["Coefficients"]], Length[rAns["InputDenominators"]]}],
 {3, 3, True, 3, 1},
 TestID -> "PolynomialAnsatz, LaurentAnsatz, and RationalAnsatz support function/derivative generators"]

VerificationTest[Module[{y, q, z, a, sigma, c0, p0, p1, p2, a0, a1, a2, a3, prob, uRes, pRes, ch, defs},
 prob = SimplestEquation`CreateProblem[
   <|"Residual" -> y''''[z] + sigma y'''[z] + y''[z] - c0 y'[z] + a y[z] y'[z],
     "Target" -> y[z], "Variable" -> z, "Assumptions" -> (p2 != 0)|>,
   <|"Equation" -> (q'[z] == p0 + p1 q[z] + p2 q[z]^2), "Target" -> q[z]|>,
   <|"Relation" -> a0 + a1 q[z] + a2 q[z]^2 + a3 q[z]^3, "Coefficients" -> {a0, a1, a2, a3}|>];
 uRes = SimplestEquation`ProfileUnion[{prob}];
 pRes = SimplestEquation`ProfilePresentation[uRes];
 ch = First[pRes["Charts"]];
 defs = First /@ Join[ch["Inline"], ch["Definitions"]];
 {ch["ChartID"], MemberQ[ch["PromotedNonzero"], a], !MemberQ[defs, a], Length[ch["Cases"]] === 5}],
 {"Riccati-3", True, True, True},
 TestID -> "ProfilePresentation promotes forced nonzero ODE parameter and resolves KS branches"]

VerificationTest[Module[{y, q, z, c0, p0, p1, p2, a0, a1, a2, prob, uRes},
 prob = SimplestEquation`CreateProblem[
   <|"Residual" -> y''[z] + y[z]^2/2 - c0 y[z], "Target" -> y[z], "Variable" -> z,
     "Assumptions" -> (p2 != 0 && c0 != 0)|>,
   <|"Equation" -> (q'[z] == p0 + p1 q[z] + p2 q[z]^2), "Target" -> q[z]|>,
   <|"Relation" -> a0 + a1 q[z] + a2 q[z]^2, "Coefficients" -> {a0, a1, a2}|>];
 uRes = SimplestEquation`ProfileUnion[{prob}];
 {AssociationQ[uRes], !FreeQ[First[uRes["Charts"]]["Guard"], c0 != 0]}],
 {True, True},
 TestID -> "ProfileUnion accepts extra ODE assumptions and preserves them in chart guards"]
