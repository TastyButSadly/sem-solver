Get[FileNameJoin[{DirectoryName[DirectoryName[$InputFileName]], "SimplestEquation", "Kernel", "SimplestEquation.wl"}]];
Module[{u,w,z,a,b,c,problem,search,nonconstant},
 problem=SimplestEquation`CreateProblem[
   <|"Residual"->u'''[z]+u[z]^2/2-135/2,"Target"->u[z],"Variable"->z|>,
   <|"Equation"->w'[z]^2==w[z]^4+w[z],"Target"->w[z]|>,
   <|"Relation"->a+b w[z]^3+c w[z] w'[z],"Coefficients"->{a,b,c}|>];
 search=SimplestEquation`SearchIdentities[problem,"TimeLimit"->12];
 Print["Coefficient condition: ",First[search["Analyses"]]["Condition"]];
 nonconstant=Select[search["Families"],!FreeQ[#["Formula"],z]&];
 Print["Verified nonconstant formulas: ",Length[nonconstant]];
 If[nonconstant=!={},Print["Example: ",First[nonconstant]["Formula"]];
   Print["Coefficient rules: ",First[nonconstant]["CoefficientRules"]];
   Print["Original and auxiliary checks: ",First[nonconstant]["Checks"]]];
 Print["Search claim: ",search["Claim"]];
 If[nonconstant==={},Exit[1]];
]
