Get[FileNameJoin[{DirectoryName[DirectoryName[$InputFileName]],"SimplestEquation","Kernel","SimplestEquation.wl"}]];
Module[{u,w,z,a0,a1,a2,a3,b,c1,p,result,clock},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->u'''[z]+u'[z]+u[z]^2/2+c1,"Target"->u[z],"Variable"->z,"Assumptions"->a3!=0|>,
  <|"Equation"->w'[z]==b-w[z]^2,"Target"->w[z]|>,
  <|"Relation"->a0+a1 w[z]+a2 w[z]^2+a3 w[z]^3,"Coefficients"->{a0,a1,a2,a3}|>];
 {clock,result}=AbsoluteTiming[SimplestEquation`SolveProblem[p,"TimeLimit"->15]];
 Print["Method: ",result["Method"],"; seconds: ",clock];
 Print["Pole orders: ",Lookup[#,"Order"]&/@result["PoleBalance"]];
 Print["Coefficient equations: ",First[result["Analyses"]]["Equations"]];
 Print["Reduce: ",First[result["Analyses"]]["Condition"]];
 Print["Verified formulas: ",Length[result["Families"]]];
 If[result["Families"]=!={},Print["Example: ",First[result["Families"]]["Formula"]];Print["Checks: ",First[result["Families"]]["Checks"]]];
 If[result["Families"]==={},Exit[1]];
];
