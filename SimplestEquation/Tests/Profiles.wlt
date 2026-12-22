VerificationTest[Module[{p,y,t,m,s,i,j,k,d,e,f,r,projected,row},
 p=SimplestEquation`CreateProblem[<|"Residual"->y''[t]+6 y[t]^2-m,"Target"->y[t],"Variable"->t|>,
 <|"Equation"->s'[t]^2==s[t]^4+d s[t]^2+e s[t]+f,"Target"->s[t]|>,
 <|"Relation"->i+j s[t]+k s[t]^2,"Coefficients"->{i,j,k}|>];
 r=SimplestEquation`SolveProblem[p,"TimeLimit"->45,"PoleAnalysis"->False];
 projected=Select[SimplestEquation`SolutionFamilies[r],#["Source"]==="OriginalCubic"&];
 row=First[projected];
 {Length[projected],row["ProfileScale"],Take[row["ProfileParameters"],2]==={0,2m},
  Length[row["IntegrationConstants"]],row["Conditions"],
  SimplestEquation`Private`ellipticReduce[D[row["Formula"],{t,2}]+6row["Formula"]^2-m],
  FreeQ[SimplestEquation`SolutionFamilies[r,"Canonical"->False],"OriginalCubic"]}],
 {1,-1,True,2,True,0,True},TestID->"Free quartic projects to a symbolic cubic preserving the target parameter"]

VerificationTest[Module[{y,t,p,g,d,q,a,b,r},
 p=SimplestEquation`CreateProblem[<|"Residual"->y''[t]-6y[t]^2,"Variable"->t,"Target"->y[t],"Assumptions"->d==0|>,
 <|"Equation"->q'[t]^2==4q[t]^3+g q[t]+d,"Target"->q[t]|>,<|"Relation"->a+b q[t],"Coefficients"->{a,b}|>];
 r=SimplestEquation`SolveProblem[p,"PoleAnalysis"->False];
 {Length[r["Families"]]>0,FreeQ[SimplestEquation`SolutionFamilies[r],"OriginalCubic"]}],
 {True,True},TestID->"Restricted invariant cannot be silently freed"]

VerificationTest[Module[{a,b,m,p},
 p=SimplestEquation`Private`profileCoordinates[{m a,b-2a},{a,b}];
 {First[p]==={b/2,b},Last[p]/.m->0,Last[p]/.{m->1,b->2}}],
 {True,True,False},TestID->"No division by a symbolic pivot in profile projection"]
