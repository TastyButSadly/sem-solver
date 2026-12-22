PacletDirectoryLoad[FileNameJoin[{DirectoryName[DirectoryName[$InputFileName]], "SimplestEquation"}]];
Needs["SimplestEquation`"];
Block[{U, z, c, A, k, q, a0, a1, a2, problem, result, record},
problem = SimplestEquation`CreateProblem[
  <|"Residual" -> U''[z] - c U[z] + 3 U[z]^2 + A,
    "Target" -> U[z], "Variable" -> z,
    "Assumptions" -> k != 0|>,
  <|"Equation" -> q'[z] == k (1 - q[z]^2),
    "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z] + a2 q[z]^2,
    "Coefficients" -> {a0,a1,a2}|>];
result = SimplestEquation`SolveProblem[problem];
record = SelectFirst[result["Families"],
  !FreeQ[#["Formula"], z] &&
  (a2 /. #["CoefficientRules"]) === -2 k^2 &];
If[!AssociationQ[record], Print["No matching record"]; $Failed,
Print["Wolfram version: ", $Version];
Print["Selected record: ", ToString[InputForm[KeyTake[record,
  {"CoefficientRules", "Conditions", "Formula", "DomainCondition", "Checks", "Status"}]]]];
Print["Unresolved: ", ToString[InputForm[result["Unresolved"]]]];
record
]
]
