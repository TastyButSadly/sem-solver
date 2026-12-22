VerificationTest[Module[{u,w,z,a,x,p,ch,fast,direct},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->u[z]^2+a,"Target"->u[z],"Variable"->z,"Domain"->Reals|>,
  <|"Equation"->w'[z]==w[z],"Target"->w[z]|>,<|"Relation"->x,"Coefficients"->{x}|>];
 ch=First[SimplestEquation`CompileProblem[p]["Charts"]];
 fast=SimplestEquation`IdentityConditions[ch]["Condition"];
 direct=SimplestEquation`IdentityConditions[ch,"CoefficientStrategy"->"Direct"]["Condition"];
 Table[With[{f=fast/.a->value,d=direct/.a->value},Resolve[ForAll[{x},Equivalent[f,d]],Reals]],{value,{-1,0,1}}]],
 {True,True,True},TestID->"Real intersection permits complex intermediate radicals"]

VerificationTest[Module[{u,w,z,p,ch},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z],"Target"->u[z],"Variable"->z,"Domain"->Reals|>,
  <|"Equation"->w'[z]^2==-(w[z]^2+1),"Target"->w[z]|>,<|"Relation"->0|>];
 ch=First[SimplestEquation`CompileProblem[p]["Charts"]];SimplestEquation`IdentityConditions[ch]["Condition"]],
 False,TestID->"A complex auxiliary seed cannot replace a nonexistent real seed"]

VerificationTest[Module[{u,w,z,p,ch},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==-(w[z]^2+1),"Target"->w[z]|>,<|"Relation"->0|>];
 ch=First[SimplestEquation`CompileProblem[p]["Charts"]];{p["Domain"],SimplestEquation`IdentityConditions[ch]["Condition"]}],
 {Complexes,True},TestID->"The default complex domain preserves complex auxiliary seeds"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u[z]^2+1,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==0,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p];AnyTrue[s["Families"],Simplify[#["Formula"]^2+1,#["Conditions"]]===0&]],
 True,TestID->"Default reconstruction retains imaginary constant solutions"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-I Sqrt[2]u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==-2w[z]^2,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"TimeLimit"->10];
 AnyTrue[s["Families"],!FreeQ[#["Formula"],z]&&#["Checks"]==={True,True}&]],
 True,TestID->"Squared auxiliary splits complex components with algebraic slopes"]

VerificationTest[Module[{u,w,z,b,k,p,s,condition},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-k u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==b w[z]^2,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"Reconstruct"->False];
 condition=Or@@Lookup[Select[s["Analyses"],#["Kind"]==="CoefficientIdentity"&],"Condition"];
 FullSimplify[condition/.#]&/@{{b->-2,k->I Sqrt[2]},{b->-2,k->-I Sqrt[2]},{b->2I,k->1+I},{b->0,k->0}}],
 {True,True,True,False},TestID->"Both parameterized square-root components retain complex and degenerate cases"]

VerificationTest[Module[{a,b,x,result,branches,coverage},
 result=SimplestEquation`Private`coefficientReduction[a x==b&&b==0,True,True,{a,b,x},Reals,"AlgebraicFirst",10];
 branches=SimplestEquation`Private`coefficientBranches[result["Condition"],{a,b,x}];coverage=Or@@Lookup[branches,"Condition"];
 With[{v={a,b,x},f=coverage},Resolve[ForAll[v,Equivalent[f,a x==0&&b==0]],Reals]]],
 True,TestID->"Zero leading coefficient retains its free-variable branch"]

VerificationTest[Module[{a,b,x,result,branches},
 result=SimplestEquation`Private`coefficientReduction[x==a&&a==b,True,True,{b,a,x},Reals,"AlgebraicFirst",10];
 branches=SimplestEquation`Private`coefficientBranches[result["Condition"],{b,a,x}];
 AllTrue[branches,Function[branch,FullSimplify[((x-a)//.branch["Rules"])==0]&&FullSimplify[((a-b)//.branch["Rules"])==0]]]],
 True,TestID->"Reconstruction rules resolve dependent equalities without discarding their conditions"]

VerificationTest[Module[{a,p,x,y,eq,vars,fast,systems},
 eq = p x (a x + p^2) == 0 && a y == x;
 vars = {a,p,x,y};
 fast = SimplestEquation`Private`coefficientReduction[eq,True,p!=0,vars,Complexes,"AlgebraicFirst",10]["Condition"];
 systems = SimplestEquation`Private`coefficientSystems[eq && p!=0,vars];
 {Length[systems], AllTrue[systems, Length[#[[2]]] < Length[vars] &],
  With[{v=vars,f=fast,s=eq && p!=0},Resolve[ForAll[v,Equivalent[f,s]],Complexes]]}],
 {3,True,True},TestID->"Factored linear elimination retains zero pivots and guarded rational back-substitution"]

VerificationTest[Module[{x,a,b,c,w,polynomials,signs,results},
 w = {a,b,c};
 polynomials = {(1+x+x^2)^2, (1+x+x^2)^2+1, x^3, -(1+x)^2, 0};
 signs = {c==-1, True, True, b==-I, True};
 results = MapThread[Function[{p,sign}, Module[{condition, projected, reference},
   condition = sign && And @@ (#==0 & /@ CoefficientList[Expand[p-(a+b x+c x^2)^2],x]);
   projected = SimplestEquation`Private`projectSquareWitnesses[condition,w,p,x];
   reference = With[{f=condition,v=w},Resolve[Exists[v,f],Complexes]];
   {projected, reference}]],{polynomials,signs}];
 results],
 {{True,True},{False,False},{False,False},{True,True},{True,True}},
 TestID->"Complex square projection covers both signs, odd degrees, degree drops and the zero polynomial"]
