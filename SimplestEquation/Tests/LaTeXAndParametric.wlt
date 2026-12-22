(* Regression tests for kernel audit fixes, Gauge depressed Riccati,
   ProfilePresentation back-compression & tautology stripping, and modular LaTeX export. *)

VerificationTest[
 Module[{u, q, z, a0, a1, p, r},
  p = SimplestEquation`CreateProblem[
    <|"Equation" -> (u''[z] - u[z] + u[z]^3 == 0), "Target" -> u[z], "Variable" -> z, "Domain" -> Complexes|>,
    <|"Equation" -> (q'[z]^2 == (q[z] - q[z]^3)^2), "Target" -> q[z]|>,
    <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>];
  r = SimplestEquation`SolveProblem[p, "TimeLimit" -> 15];
  r["Unresolved"] === {} && Length[r["Families"]] > 0 &&
    !AnyTrue[r["Families"], !FreeQ[#, s_Symbol /; StringMatchQ[SymbolName[s], "v" ~~ DigitCharacter ..]] &]
 ],
 True,
 TestID -> "Audit-SquaredBernoulli-NoLeakedState"
]

VerificationTest[
 Module[{u, q, z, a0, a1, p0, p2, p, gn},
  p = SimplestEquation`CreateProblem[
    <|"Equation" -> (u''[z] - 2 u[z]^3 + 2 u[z] == 0), "Target" -> u[z], "Variable" -> z, "Assumptions" -> (p2 != 0)|>,
    <|"Equation" -> (q'[z] == p0 + p2 q[z]^2), "Target" -> q[z]|>,
    <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>];
  gn = SimplestEquation`GaugeNormalizeProblem[p];
  TrueQ[gn["Normalized"]] && gn["GaugeMode"] === "Scaling" &&
    FreeQ[Coefficient[Expand[gn["Problem"]["Auxiliary"]], q[z], 1], _?(# =!= 0 &)]
 ],
 True,
 TestID -> "Gauge-DepressedRiccati-NoSpuriousLinearTerm"
]

VerificationTest[
 Module[{y, z, sigma, c0, a, tex},
  tex = SimplestEquation`FormatEquationLaTeX[
    a y[z] y'[z] - c0 y'[z] + y''[z] + sigma y'''[z] + y''''[z], y[z], z,
    "TargetSymbol" -> "y", "Aliases" -> <|sigma -> "\\sigma", c0 -> "C_0", a -> "a"|>];
  StringStartsQ[tex, "y^{(4)}"] && StringContainsQ[tex, "\\sigma\\,y'''"] &&
    StringContainsQ[tex, "C_0\\,y'"] && StringEndsQ[tex, " = 0"]
 ],
 True,
 TestID -> "LaTeX-KudryashovCanonicalOrdering"
]

VerificationTest[
 Module[{u, q, z, a0, a1, p, r, body, wrap},
  p = SimplestEquation`CreateProblem[
    <|"Equation" -> (u''[z] - 2 u[z]^3 + 2 u[z] == 0), "Target" -> u[z], "Variable" -> z|>,
    <|"Equation" -> (q'[z] == 1 - q[z]^2), "Target" -> q[z]|>,
    <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>];
  r = SimplestEquation`SolveProblem[p, "TimeLimit" -> 10];
  body = SimplestEquation`ToLaTeXContent[r];
  wrap = SimplestEquation`ToLaTeXWrapper["", "Inline" -> False, "ContentPath" -> "frag.tex"];
  StringQ[body] && !StringContainsQ[body, "\\documentclass"] &&
    StringContainsQ[wrap, "\\documentclass"] && StringContainsQ[wrap, "\\input{frag.tex}"]
 ],
 True,
 TestID -> "LaTeX-StrictContentWrapperSeparation"
]

VerificationTest[
 Module[{y, q, z, a0, a1, alpha, beta, nu, mu, c0, p1, p2, p0, pr, ur, pres, ch, names, rules, defText},
  pr = SimplestEquation`CreateProblem[
    <|"Residual" -> y'''[z] + y[z] y'[z] + nu y[z]^2 y'[z] - mu y''[z] - c0 y'[z] - alpha y[z] - beta y[z]^2,
      "Target" -> y[z], "Variable" -> z, "Assumptions" -> (p2 != 0 && nu != 0)|>,
    <|"Equation" -> (q'[z] == p0 + p1 q[z] + p2 q[z]^2), "Target" -> q[z]|>,
    <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>];
  ur = SimplestEquation`ProfileUnion[{pr}];
  pres = SimplestEquation`ProfilePresentation[ur];
  ch = First[pres["Charts"]];
  names = Join[Take[{"A", "B", "C", "D"}, ur["AmplitudeCount"]], {"K", "r", "s", "t", "G", "J", "L", "q", "v", "X"}];
  rules = Thread[Join[ur["Coordinates"], ur["States"], {ur["Value"]}] -> (Symbol /@ names)];
  defText = ToString[ch["Definitions"] /. rules, InputForm];
  MemberQ[SymbolName /@ (ch["TautologicalNonzero"] /. rules), "B"] &&
    StringContainsQ[defText, "-2*A*beta"]
 ],
 True,
 TestID -> "ProfilePresentation-TautologyAndBackCompression"
]
