VerificationTest[Module[{u,w,z,a,A,p,s,condition},
 p=SimplestEquation`CreateProblem[<|"Residual"->u''[z]-u'[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==w[z]^2+a,"Target"->w[z]|>,<|"Relation"->A w[z],"Coefficients"->{A}|>];
 s=SimplestEquation`SolveProblem[p,"Reconstruct"->False];
 condition=Or@@Lookup[Select[s["Analyses"],#["Kind"]==="CoefficientIdentity"&],"Condition"];
 {With[{f=condition,v={a,A}},Resolve[ForAll[v,Equivalent[f,a==0||A==0]],Complexes]],s["CoefficientClassification"]["Status"]}],
 {True,"CompleteForSelectedAnsatz"},TestID->"Parameter specialization creates the missing exponential component"]

VerificationTest[Module[{u,w,z,a,A,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u''[z]-u'[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==w[z]^2+a,"Target"->w[z]|>,<|"Relation"->A w[z],"Coefficients"->{A}|>];
 s=SimplestEquation`SolveProblem[p,"TimeLimit"->5];
 AnyTrue[s["Families"],!FreeQ[#["Formula"],z]&&#["Checks"]==={True,True}&&
   !FreeQ[#["Formula"],A]&]],True,TestID->"New component reconstructs before generic auxiliary solving"]

VerificationTest[Module[{u,w,z,a,k,p,s,condition},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-k(u[z]^2-1),"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==(w[z]^2-1)^2+a,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"Reconstruct"->False];
 condition=Or@@Lookup[Select[s["Analyses"],#["Kind"]==="CoefficientIdentity"&],"Condition"];
 FullSimplify[condition/.#]&/@{{a->0,k->1},{a->0,k->-1},{a->1,k->1}}],
 {True,True,False},TestID->"Parameterized quartic retains both newly split quadratic flows"]

VerificationTest[Module[{u,w,z,a,b,c,k,p,s,condition},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-k u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==a w[z]^4+b w[z]^2+c,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"Reconstruct"->False];
 condition=Or@@Lookup[Select[s["Analyses"],#["Kind"]==="CoefficientIdentity"&],"Condition"];
 With[{f=condition,v={a,b,c,k}},Resolve[ForAll[v,Equivalent[f,a==0&&c==0&&b==k^2&&k!=0]],Complexes]]],
 True,TestID->"Quartic degree drop is retained without leading-coefficient division"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==0,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"Reconstruct"->False];
 Lookup[Select[s["Analyses"],#["Kind"]==="CoefficientIdentity"&],"Condition"]],
 {False,False},TestID->"Zero auxiliary polynomial has only equilibrium dynamics"]

VerificationTest[Module[{u,w,z,B,p,candidates},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-B u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==B w[z],"Target"->w[z]|>,<|"Relation"->w[z]|>];
 candidates=Select[SimplestEquation`Private`quadraticCandidates[p],#["InitialChart"]==="Reciprocal"&];
 AllTrue[candidates,FullSimplify[#["Conditions"]/.First[#["Constants"]]->0]===False&]],
 True,TestID->"A projective denominator that vanishes identically is excluded"]

VerificationTest[Module[{u,w,z,k,p,v},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-u[z],"Target"->u[z],"Variable"->z,"Domain"->Reals|>,
  <|"Equation"->w'[z]==w[z],"Target"->w[z]|>,<|"Relation"->w[z]|>];
 v=SimplestEquation`VerifySolution[p,k Exp[z]];
 {v["RealityCondition"]=!=True,!FreeQ[v["RealityCondition"]|v["LocalDomainCertificate"],k],
  SimplestEquation`VerifySolution[p,k Exp[z],Element[k,Reals]]["Status"]}],
 {True,True,"Verified"},TestID->"Real coefficients do not silently declare integration constants real"]

VerificationTest[Module[{u,w,z,p,v},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==w[z],"Target"->w[z]|>,<|"Relation"->7|>];
 v=SimplestEquation`VerifySolution[p,Exp[z]];
 {v["OutputConstantCondition"],v["Status"],v["DomainExistence"]}],
 {True,"Verified","Established"},TestID->"A nonconstant auxiliary solution can produce a constant output"]

VerificationTest[Module[{u,w,z,p},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==0,"Target"->w[z]|>,<|"Relation"->w[z]/w[z]|>];
 SimplestEquation`VerifySolution[p,0]["Status"]],
 "Rejected",TestID->"A canceled denominator cannot admit a forbidden constant trajectory"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z],"Target"->u[z],"Variable"->z,"Domain"->Reals|>,
  <|"Equation"->w'[z]^2==-2w[z]^2,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p];
 {Lookup[Select[s["Analyses"],#["Kind"]==="CoefficientIdentity"&],"Condition"],
  Length[s["Families"]]>0&&AllTrue[s["Families"],TrueQ[FullSimplify[#["Formula"]==0,#["Conditions"]]]&]}],
 {{False,False},True},TestID->"Negative squared slope retains real equilibria only"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]^2-4u[z]^3,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==4w[z]^3,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"TimeLimit"->10];
 AnyTrue[s["Families"],!FreeQ[#["Formula"],z]&&#["Checks"]==={True,True}&]],
 True,TestID->"A triple cubic root retains the rational degeneration of the elliptic family"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-I,"Target"->u[z],"Variable"->z,"Domain"->Reals|>,
  <|"Equation"->w'[z]==I,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"Reconstruct"->False];
 {First[s["Analyses"]]["Condition"],SimplestEquation`VerifySolution[p,I z]["Status"]}],
 {False,"Rejected"},TestID->"One real point does not establish a real local solution interval"]
