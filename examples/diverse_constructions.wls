(* Runnable showcase of diverse simplest equations and ansatzes in SimplestEquation.
   Run with:  wolframscript -file examples/diverse_constructions.wls *)

root = DirectoryName[DirectoryName[$InputFileName]];
PacletDirectoryLoad[FileNameJoin[{root, "SimplestEquation"}]];
Needs["SimplestEquation`"];

Print["=== 1. Riccati + polynomial ansatz (phi^4) + readable step logs ==="];
p1 = CreateProblem[
  <|"Equation" -> (u''[z] - 2 u[z]^3 + 2 u[z] == 0), "Target" -> u[z], "Variable" -> z|>,
  <|"Equation" -> (q'[z] == 1 - q[z]^2), "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>];
r1 = SolveProblem[p1];
PrintSemSteps[r1];
Print["\n--- LaTeX content ---\n", ToLaTeXContent[r1]];

Print["\n=== 2. Bernoulli (degree 3) + affine ansatz (parametric Duffing) ==="];
p2 = CreateProblem[
  <|"Equation" -> (u''[z] + alpha u[z] + beta u[z]^3 == 0), "Target" -> u[z], "Variable" -> z,
    "Assumptions" -> (alpha != 0 && beta != 0)|>,
  <|"Equation" -> (q'[z] == k1 q[z] + k2 q[z]^3), "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>];
r2 = SolveProblem[p2, "TimeLimit" -> 20];
Print["Status: ", r2["Status"], "  Families: ", Length[SolutionFamilies[r2]]];

Print["\n=== 3. Weierstrass cubic + affine ansatz (KdV) ==="];
p3 = CreateProblem[
  <|"Equation" -> (u''[z] - c u[z] + 3 u[z]^2 + A == 0), "Target" -> u[z], "Variable" -> z|>,
  <|"Equation" -> (q'[z]^2 == 4 q[z]^3 - g2 q[z] - g3), "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>];
r3 = SolveProblem[p3, "TimeLimit" -> 25];
Print["Status: ", r3["Status"], "  Families: ", Length[SolutionFamilies[r3]]];

Print["\n=== 4. Extended SEM: 3rd-order linear ODE + logarithmic derivative q'/q (STO) ==="];
p4 = CreateProblem[
  <|"Equation" -> (u''[z] + 3 u[z] u'[z] + u[z]^3 - c u[z] - A == 0), "Target" -> u[z], "Variable" -> z|>,
  <|"Equation" -> (q'''[z] == c q'[z] + A q[z]), "Target" -> q[z]|>,
  <|"Relation" -> a q'[z]/q[z], "Coefficients" -> {a}|>];
r4 = SolveProblem[p4, "TimeLimit" -> 20];
Print["Status: ", r4["Status"], "  Analyses conditions: ", Lookup[r4["Analyses"], "Condition"]];
