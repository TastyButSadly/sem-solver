(* 01_nlin-0406007, PDF pp. 9-12, (3.5), (3.25)-(3.26).
   Odd cubic subansatz, sigma=C0=0; both published parameter branches. *)
VerificationTest[Module[{u,w,z,a0,a1,a2,a3,b,k,p,c,identity},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->u'''[z]+u'[z]+u[z]^2/2+k,"Target"->u[z],"Variable"->z,"Assumptions"->a3!=0|>,
  <|"Equation"->w'[z]==b-w[z]^2,"Target"->w[z]|>,
  <|"Relation"->a0+a1 w[z]+a2 w[z]^2+a3 w[z]^3,"Coefficients"->{a0,a1,a2,a3}|>];
 c=SimplestEquation`CompileProblem[p]; identity=SimplestEquation`IdentityConditions[First[c["Charts"]]];
 FullSimplify[identity["Condition"]/.#]& /@ {
  {a0->0,a1->-270/19,a2->0,a3->120,b->11/76,k->-4950/6859},
  {a0->0,a1->90/19,a2->0,a3->120,b->-1/76,k->450/6859}}],
 {True,True},TestID->"Paper 01 KS: both coefficient branches found from unspecified cubic"]

VerificationTest[Module[{u,w,z,p,aux},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->u'''[z]+u'[z]+u[z]^2/2-4950/6859,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==11/76-w[z]^2,"Target"->w[z]|>,
  <|"Relation"->-270/19 w[z]+120 w[z]^3|>];
 aux=Sqrt[11/76] Tanh[Sqrt[11/76] z];SimplestEquation`VerifySolution[p,aux]["Checks"]],
 {True,True},TestID->"Paper 01 KS hyperbolic profile checked in original ODE"]

VerificationTest[Module[{u,w,z,p,aux},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->u'''[z]+u'[z]+u[z]^2/2+450/6859,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==-1/76-w[z]^2,"Target"->w[z]|>,
  <|"Relation"->90/19 w[z]+120 w[z]^3|>];
 aux=-Sqrt[1/76] Tan[Sqrt[1/76] z];SimplestEquation`VerifySolution[p,aux]["Checks"]],
 {True,True},TestID->"Paper 01 KS trigonometric profile checked in original ODE"]

(* 01, PDF p. 7, theorem 2.3, (2.31), a=0,b=-4,c=-1.
   A derivative-identity fixture, not a separate physical PDE benchmark. *)
VerificationTest[Module[{u,w,z,a0,a1,p,c,identity},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->Derivative[4][u][z]-120 u[z]^3+72 u[z]+12,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==4 w[z]^3-4 w[z]-1,"Target"->w[z]|>,
  <|"Relation"->a0+a1 w[z],"Coefficients"->{a0,a1}|>];
 c=SimplestEquation`CompileProblem[p];identity=SimplestEquation`IdentityConditions[First[c["Charts"]]];
 {Simplify[identity["Condition"]/.{a0->0,a1->1}],
  SimplestEquation`VerifySolution[p,WeierstrassP[z,{4,1}],a0==0&&a1==1]["Checks"]}],
 {True,{True,True}},TestID->"Paper 01 cubic theorem: coefficient search and Weierstrass verification"]

(* 01, PDF pp. 14-15, (4.1), (4.3)-(4.8), (4.11):
   gamma=1,alpha=beta=C0=a=b=0,c=1,d=0,C1=-135/2.
   Nondegenerate quartic P=q^4+q, discriminant=-27. *)
VerificationTest[Module[{u,w,z,a,b,c,p,compiled,identity},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->u'''[z]+u[z]^2/2-135/2,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==w[z]^4+w[z],"Target"->w[z]|>,
  <|"Relation"->a+b w[z]^3+c w[z] w'[z],"Coefficients"->{a,b,c}|>];
 compiled=SimplestEquation`CompileProblem[p];identity=SimplestEquation`IdentityConditions[First[compiled["Charts"]]];
 {Simplify[identity["Condition"]/.{a->15,b->60,c->-60}],
  Simplify[identity["Condition"]/.{a->-15,b->-60,c->-60}],
  SimplestEquation`VerifySolution[p,1/(4 WeierstrassP[z+1,{0,-1/16}]),a==15&&b==60&&c==-60]["Checks"]}],
 {True,True,{True,True}},TestID->"Paper 01 quartic: both published signs found and elliptic formula verified"]

VerificationTest[Module[{u,w,z,p,result},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->u'''[z]+u[z]^2/2-135/2,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==w[z]^4+w[z],"Target"->w[z]|>,
  <|"Relation"->15+60 w[z]^3-60 w[z] w'[z]|>];
 result=SimplestEquation`SolveProblem[p,"Reconstruct"->False];
 {result["Status"],First[result["Analyses"]]["Condition"]}],
 {"CoefficientConditionsComputed",True},TestID->"Paper 01 fixed quartic link: classical coefficient identity"]

VerificationTest[Module[{u,w,z,a,b,p,result},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->u''[z]-2 u[z]^3+2 u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==1-w[z]^2,"Target"->w[z]|>,
  <|"Relation"->a+b w[z],"Coefficients"->{a,b}|>];
 result=SimplestEquation`SearchIdentities[p,"TimeLimit"->10];
 Length[result["Families"]]>0 && AnyTrue[result["Families"],!FreeQ[#["Formula"],z]&]],
 True,TestID->"Automatic coefficient search reconstructs nonconstant explicit profiles"]
