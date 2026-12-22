VerificationTest[Module[{u,w,z,p,candidates},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-2I u[z]^2-3u[z]+1/2,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==2I w[z]^2+3w[z]-1/2,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 candidates=SimplestEquation`Private`quadraticCandidates[p];
 AllTrue[candidates,SimplestEquation`VerifySolution[p,#["Formula"],#["Conditions"]]["Checks"]==={True,True}&]],
 True,TestID->"Quadratic linearization satisfies both ODEs for complex coefficients"]

VerificationTest[Module[{u,w,z,p,candidate,formula},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]+u[z]^2-2I u[z]-1,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==-w[z]^2+2I w[z]+1,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 candidate=SelectFirst[SimplestEquation`Private`quadraticCandidates[p],#["InitialChart"]==="Reciprocal"&];
 formula=candidate["Formula"]/.First[candidate["Constants"]]->0;
 {Together[formula-I-1/z]===0,SimplestEquation`VerifySolution[p,formula]["Checks"]}],
 {True,{True,True}},TestID->"Zero discriminant retains a complex solution with a pole at the origin"]

VerificationTest[Module[{u,w,z,p,candidates,formulas},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]+1+u[z]^2,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==-1-w[z]^2,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 candidates=SimplestEquation`Private`quadraticCandidates[p];
 formulas=(#["Formula"]/.First[#["Constants"]]->0&)/@candidates;
 MapThread[TrueQ[FullSimplify[Together[TrigToExp[#1-#2]]==0]]&,{formulas,{-Tan[z],Cot[z]}}]],
 {True,True},TestID->"Two projective charts retain tangent and cotangent families"]

VerificationTest[Module[{u,w,z,p,candidate,k},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-2,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==2,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 candidate=First[SimplestEquation`Private`quadraticCandidates[p]];k=First[candidate["Constants"]];
 Together[candidate["Formula"]-k-2z]===0],
 True,TestID->"Vanishing quadratic and linear coefficients give the constant-flow solution"]

VerificationTest[Module[{u,w,z,p,result},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-1-u[z]^2,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==(1+w[z]^2)^2,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 result=SimplestEquation`SolveProblem[p,"TimeLimit"->10];
 AnyTrue[result["Families"],!FreeQ[#["Formula"],z]&&#["Checks"]==={True,True}&]],
 True,TestID->"Degenerate quartic components reconstruct nonconstant Riccati solutions"]
