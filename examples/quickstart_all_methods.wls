(* Quickstart covering ALL supported methods in SimplestEquation (Wolfram Language).
   Run with:  wolframscript -file examples/quickstart_all_methods.wls *)

root = DirectoryName[DirectoryName[$InputFileName]];
PacletDirectoryLoad[FileNameJoin[{root, "SimplestEquation"}]];
Needs["SimplestEquation`"];

Print["=== 1. PDE reduction + PoleBalance + AutoAnsatz + Gauge + Riccati (KdV-Burgers) ==="];
red = SimplestEquation`ReducePDE[
  D[u[x, t], t] + a u[x, t] D[u[x, t], x] + b D[u[x, t], {x, 2}] + c D[u[x, t], {x, 3}] == 0,
  u[x, t], y[z], "Integrate" -> True];
Print["Reduced ODE: ", red["Residual"]];
Print["Pole balance: ", SimplestEquation`PoleBalance[red["Residual"], red["Target"], red["Variable"]]];
auxRic = <|"Equation" -> (q'[z] == p0 + p1 q[z] + p2 q[z]^2), "Target" -> q[z]|>;
ansList = SimplestEquation`AutoAnsatz[red, auxRic];
p1 = SimplestEquation`CreateProblem[
  Join[KeyTake[red, {"Residual", "Target", "Variable"}], <|"Assumptions" -> (a != 0 && b != 0 && c != 0 && p2 != 0)|>],
  auxRic,
  KeyTake[First[ansList], {"Relation", "Coefficients", "InputDenominators"}]];
gn = SimplestEquation`GaugeNormalizeProblem[p1];
If[TrueQ[gn["Normalized"]], p1 = gn["Problem"]];
r1 = SimplestEquation`SolveProblem[p1, "TimeLimit" -> 25];
SimplestEquation`PrintSemSteps[r1];
Print["\n--- Embeddable LaTeX body ---\n", SimplestEquation`ToLaTeXContent[r1]];

Print["\n=== 2. Bernoulli auxiliary (degree 3, parametric Duffing ODE) ==="];
p2 = SimplestEquation`CreateProblem[
  <|"Equation" -> (u''[z] + alpha u[z] + beta u[z]^3 == 0), "Target" -> u[z], "Variable" -> z,
    "Assumptions" -> (alpha != 0 && beta != 0)|>,
  <|"Equation" -> (q'[z] == k1 q[z] + k2 q[z]^3), "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>];
r2 = SimplestEquation`SolveProblem[p2, "TimeLimit" -> 20];
Print["Status: ", r2["Status"], "  Families: ", Length[SimplestEquation`SolutionFamilies[r2]]];

Print["\n=== 3. Weierstrass cubic (KdV ODE) ==="];
p3 = SimplestEquation`CreateProblem[
  <|"Equation" -> (u''[z] - c u[z] + 3 u[z]^2 + A == 0), "Target" -> u[z], "Variable" -> z|>,
  <|"Equation" -> (q'[z]^2 == 4 q[z]^3 - g2 q[z] - g3), "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>];
r3 = SimplestEquation`SolveProblem[p3, "TimeLimit" -> 25];
Print["Status: ", r3["Status"], "  Families: ", Length[SimplestEquation`SolutionFamilies[r3]]];

Print["\n=== 4. Weierstrass cubic WITH derivative ansatz a0 + a1 q + b0 q' (KS ODE) ==="];
p4 = SimplestEquation`CreateProblem[
  <|"Equation" -> (u''''[z] + sigma u'''[z] + u''[z] - c0 u'[z] + a u[z] u'[z] == 0),
    "Target" -> u[z], "Variable" -> z, "Assumptions" -> (a != 0)|>,
  <|"Equation" -> (q'[z]^2 == 4 q[z]^3 - g2 q[z] - g3), "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z] + b0 q'[z], "Coefficients" -> {a0, a1, b0}|>];
r4 = SimplestEquation`SolveProblem[p4, "TimeLimit" -> 25];
Print["Status: ", r4["Status"], "  Families: ", Length[SimplestEquation`SolutionFamilies[r4]]];

Print["\n=== 5. Quartic auxiliary (stationary Schrodinger / NLS) ==="];
p5 = SimplestEquation`CreateProblem[
  <|"Equation" -> (u''[z] - u[z] + 2 u[z]^3 == 0), "Target" -> u[z], "Variable" -> z|>,
  <|"Equation" -> (q'[z]^2 == E0 + q[z]^2 - q[z]^4), "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>];
r5 = SimplestEquation`SolveProblem[p5, "TimeLimit" -> 20];
Print["Status: ", r5["Status"], "  Families: ", Length[SimplestEquation`SolutionFamilies[r5]]];

Print["\n=== 6. Extended SEM: 3rd-order linear ODE + logarithmic derivative a q'/q (STO) ==="];
p6 = SimplestEquation`CreateProblem[
  <|"Equation" -> (u''[z] + 3 u[z] u'[z] + u[z]^3 - c u[z] - A == 0), "Target" -> u[z], "Variable" -> z|>,
  <|"Equation" -> (q'''[z] == c q'[z] + A q[z]), "Target" -> q[z]|>,
  <|"Relation" -> a q'[z]/q[z], "Coefficients" -> {a}|>];
r6 = SimplestEquation`SolveProblem[p6, "TimeLimit" -> 20];
Print["Status: ", r6["Status"], "  Conditions: ", Lookup[r6["Analyses"], "Condition"]];

Print["\n=== 7. Independent verification of a candidate formula (phi^4 tanh) ==="];
p7 = SimplestEquation`CreateProblem[
  <|"Equation" -> (u''[z] - 2 u[z]^3 + 2 u[z] == 0), "Target" -> u[z], "Variable" -> z|>,
  <|"Equation" -> (q'[z] == 1 - q[z]^2), "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>];
Print["VerifySolution: ", SimplestEquation`VerifySolution[p7, Tanh[z], a0 == 0 && a1 == 1]];
