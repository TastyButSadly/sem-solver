BeginPackage["KudryashovSEMBenchmark`"];

BenchmarkCases::usage = "BenchmarkCases[] returns the 42 symbolic inputs and three exact controls.";
EquationGroups::usage = "EquationGroups[] returns the manuscript equations and their ODE residuals.";

Begin["`Private`"];

Clear[u, x, t, y, q, z, mu, nu, alpha, beta, delta, sigma, a, b, c0, c1,
  p0, p1, p2, p3, p4, a0, a1, a2, a3, b0];

(* ODEs (8)-(14). Subscripts u_zz in (10)-(11) and x in (14) are
   read as y_zz and z, respectively. See README for the source discrepancy. *)
writtenODEs = {
  {8, 2, y''[z] + y[z]^2/2 - mu y'[z] - c0 y[z] + c1},
  {9, 1, y''[z] + y[z]^3/3 - mu y'[z] - c0 y[z] + c1},
  {10, 2, y'''[z] + y[z] y'[z] - mu y''[z] - c0 y'[z] - alpha y[z] - beta y[z]^2},
  {11, 1, y'''[z] + y[z] y'[z] + nu y[z]^2 y'[z] - mu y''[z] - c0 y'[z] - alpha y[z] - beta y[z]^2},
  {12, 3, y''''[z] + sigma y'''[z] + y''[z] - c0 y'[z] + a y[z] y'[z]},
  {13, 2, y''''[z] + sigma y'''[z] + y''[z] - c0 y'[z] + a y[z] y'[z] + b D[y[z]^2, {z, 2}]},
  {14, 1, y''''[z] + sigma y'''[z] + y''[z] - c0 y'[z] + a y[z] y'[z] + b D[y[z]^2, {z, 2}] -
    alpha D[y[z]^3, z] - delta D[y[z]^3, {z, 2}]}
};

travelingWaveResidual[residual_] := residual /. {
  HoldPattern[Derivative[i_, j_][u][x, t]] :> (-c0)^j Derivative[i + j][y][z],
  u[x, t] -> y[z]
};

travelingWaveEquations[] := Module[{f = u[x, t], ut, ux, uxx, uxxx, uxxxx, pdes, reductions},
  ut = D[f, t]; ux = D[f, x]; uxx = D[f, {x, 2}];
  uxxx = D[f, {x, 3}]; uxxxx = D[f, {x, 4}];
  pdes = {
    ut + f ux + uxxx - mu uxx,
    ut + f^2 ux + uxxx - mu uxx,
    ut + f ux + uxxx - mu uxx - alpha f - beta f^2,
    ut + f ux + nu f^2 ux + uxxx - mu uxx - alpha f - beta f^2 - delta f^3,
    ut + uxx + sigma uxxx + uxxxx + a f ux,
    ut + uxx + sigma uxxx + uxxxx + a f ux + b D[f^2, {x, 2}],
    ut + (1 + mu) uxx + sigma uxxx + uxxxx + (a + alpha) f^2 ux +
      beta D[f^2, {x, 2}] + delta D[f^3, {x, 2}]
  };
  reductions = travelingWaveResidual /@ pdes;
  (* The first two residuals are total derivatives. Keep the integration constant. *)
  reductions[[1]] = y''[z] - mu y'[z] - c0 y[z] + y[z]^2/2 + c1;
  reductions[[2]] = y''[z] - mu y'[z] - c0 y[z] + y[z]^3/3 + c1;
  MapThread[<|"Number" -> #1, "PoleOrder" -> #2, "Original" -> #3,
    "Residual" -> #4, "Integrated" -> (#1 <= 2)|> &,
    {Range[7], {2, 1, 2, 1, 3, 2, 1}, pdes, reductions}]
];

EquationGroups[] := Join[travelingWaveEquations[],
  (<|"Number" -> #[[1]], "PoleOrder" -> #[[2]], "Original" -> #[[3]], "Residual" -> #[[3]]|> & /@ writtenODEs)];

auxiliaries = {
  <|"Name" -> "riccati", "Number" -> 15, "Leading" -> p2,
    "Equation" -> (q'[z] == p0 + p1 q[z] + p2 q[z]^2),
    "ControlParameters" -> {p0 -> 1, p1 -> 0, p2 -> -1},
    "ControlCoefficients" -> {a0 -> 12, a1 -> 0, a2 -> -12}, "Profile" -> Tanh[z]|>,
  <|"Name" -> "cubic", "Number" -> 17, "Leading" -> p3,
    "Equation" -> (q'[z]^2 == p0 + p1 q[z] + p2 q[z]^2 + p3 q[z]^3),
    "ControlParameters" -> {p0 -> 0, p1 -> 0, p2 -> 4, p3 -> -4},
    "ControlCoefficients" -> {a0 -> 0, a1 -> 12}, "Profile" -> Sech[z]^2|>,
  <|"Name" -> "quartic", "Number" -> 16, "Leading" -> p4,
    "Equation" -> (q'[z]^2 == p0 + p1 q[z] + p2 q[z]^2 + p3 q[z]^3 + p4 q[z]^4),
    "ControlParameters" -> {p0 -> 0, p1 -> 0, p2 -> 1, p3 -> 0, p4 -> -1},
    "ControlCoefficients" -> {a0 -> 0, a1 -> 0, a2 -> 12}, "Profile" -> Sech[z]|>
};

ansatz["cubic", 1] := <|"Relation" -> a0 + b0 q'[z]/q[z], "Coefficients" -> {a0, b0}|>;
ansatz["cubic", 2] := <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>;
ansatz["cubic", 3] := <|"Relation" -> a0 + a1 q[z] + b0 q'[z], "Coefficients" -> {a0, a1, b0}|>;
ansatz["riccati" | "quartic", order_] := With[{coefficients = Take[{a0, a1, a2, a3}, order + 1]},
  <|"Relation" -> coefficients . Table[q[z]^k, {k, 0, order}], "Coefficients" -> coefficients|>
];

makeCase[{number_, order_, residual_}, auxiliary_, control_] := Module[{rules, problem},
  rules = If[control, Join[{mu -> 0, c0 -> 4, c1 -> 0}, auxiliary["ControlParameters"]], {}];
  problem = With[{original = residual /. rules, simplest = auxiliary["Equation"] /. rules,
      leading = auxiliary["Leading"] /. rules, relation = ansatz[auxiliary["Name"], order]},
    SimplestEquation`CreateProblem[
      <|"Residual" -> original, "Target" -> y[z], "Variable" -> z,
        "Assumptions" -> (leading != 0)|>,
      <|"Equation" -> simplest, "Target" -> q[z]|>, relation]
  ];
  <|"ID" -> If[control, "control", "ode-" <> ToString[number]] <> "-" <> auxiliary["Name"],
    "ODE" -> number, "Auxiliary" -> auxiliary["Name"], "AuxiliaryNumber" -> auxiliary["Number"],
    "PoleOrder" -> order, "Problem" -> problem,
    "Control" -> If[control,
      <|"Rules" -> auxiliary["ControlCoefficients"], "Profile" -> auxiliary["Profile"]|>, None]|>
];

BenchmarkCases[] := Join[
  Flatten[Table[makeCase[Lookup[equation, {"Number", "PoleOrder", "Residual"}], auxiliary, False],
    {equation, EquationGroups[]}, {auxiliary, auxiliaries}], 1],
  Table[makeCase[First[writtenODEs], auxiliary, True], {auxiliary, auxiliaries}]
];

End[];
EndPackage[];
