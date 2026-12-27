VerificationTest[
 Module[{a,b,x,chart,decode},
  chart=SimplestEquation`Private`generatorChart[(a Cosh[z]+Sinh[z])/(b Sinh[z]+Cosh[z]),z,Identity];
  decode[terms_]:=Total[(Last[#] x^First[First[#]])&/@terms];
  {chart["basis"], Together[(Divide@@(decode/@chart["terms"]))-
    (a (x+1)+x-1)/(b (x-1)+x+1)]}],
 {{E^(2 z)},0},TestID->"exponential-reverse"]

VerificationTest[
 SimplestEquation`Private`generatorChart[Sin[z]+Sin[z^2],z,Identity],
 Null,TestID->"mixed-arguments-fallback"]

VerificationTest[
 Module[{x,y,z,keys=SimplestEquation`Private`reducedGuardKeys},
   keys[x==0 && y==x && z!=0,z]===keys[y==0 && x==0 && 2 z!=0,z]],
 True,TestID->"guard-substitution"]

VerificationTest[
 Module[{x,z,f},
  f=<|"Conditions"->x!=0,"ParameterCondition"->x==2,
      "DomainCondition"->z!=0,"RealityCondition"->x>0|>;
  SimplestEquation`Private`fullGuard[f] === (x!=0 && x==2 && z!=0 && x>0)],
 True,TestID->"all-source-conditions"]

VerificationTest[
 Module[{p,a,z,result},
  result=SimplestEquation`Private`projectSolutionGuard[a p==1 && z!=0,{p,z},Complexes];
  SameQ[Sort[List@@result],Sort[{p!=0,z!=0}]]],
 True,TestID->"projection-retains-domain-and-zero-stratum"]
VerificationTest[
 Module[{p,a},
  SimplestEquation`Private`projectSolutionGuard[a^2==p,{p},Complexes] === True],
 True,TestID->"complex-projection-keeps-all-base-values"]

VerificationTest[
 Module[{a,p,proof},
   proof=SimplestEquation`Private`projectGuardResult[
     Element[a|p,Complexes] && a Sqrt[p]==1,{p},Complexes];
   TrueQ[FullSimplify[Equivalent[proof,p!=0],Element[p,Complexes]]] ||
   proof===(Sqrt[p]!=0)],
 True,TestID->"projection-domain-declaration-and-radical-coefficient"]

VerificationTest[
 Module[{a,p,proof},
   proof=SimplestEquation`Private`projectGuardResult[
     (a==0 && p==0) || a p==1,{p},Complexes];
   proof===True],
 True,TestID->"projection-of-disjunctive-guard"]

VerificationTest[
 Module[{z,g,h,x,y,form,normalize=SimplestEquation`Private`canonicalPresentation},
   x=WeierstrassP[z,{g,h}]; y=WeierstrassPPrime[z,{g,h}];
   form=normalize[1/y,{{},{z!=0}},z,{}];
   {Together[First[form]-y/(4 x^3-g x-h)]===0,MemberQ[Flatten[form[[2]]],z!=0],
     MemberQ[Flatten[form[[2]]],y!=0]}],
 {True,True,True},TestID->"curve-normalization-preserves-original-domain"]

VerificationTest[
 Module[{z,g,h,x,y,f},
   x=WeierstrassP[z,{g,h}];y=WeierstrassPPrime[z,{g,h}];
   f=1/(1+y);
   SimplestEquation`Private`rationalCurveForm[f]===f],
 True,TestID->"curve-normalization-rejects-new-pole"]

VerificationTest[
 Module[{z,a,p,x=SimplestEquation`Private`semA1,v,guard,chart},
   chart=SimplestEquation`Private`canonicalPresentation[
     p+2 x,{{x==a},{z-x!=0}},z,SymbolName /@ {a,p}];
   {v,guard}=Take[chart,2];
   {Last[chart],FreeQ[guard,x],
     Reduce[Xor[And@@Flatten[guard],v==p+2 a && z!=a],{v,p,a,z},Complexes]===False}],
 {True,True,True},TestID->"constant-value-coordinate-transports-guard"]

VerificationTest[
 Module[{z,chart},
   chart=SimplestEquation`Private`canonicalPresentation[(z^2-1)/(z-1),{{},{}},z,{}];
   {chart[[1]],chart[[2]]}==={1+z,{{},{z-1!=0}}}],
 True,TestID->"rational-cancellation-keeps-removable-hole"]

VerificationTest[
 Module[{z, c, a=SimplestEquation`Private`semA1, u, v, compact=SimplestEquation`Private`canonicalPresentation},
   u=compact[a c/(1+c z),{{},{a!=0,1+c z!=0}},z,{},{c}];
   v=compact[-a c/(-1+c z),{{},{a!=0,-1+c z!=0}},z,{},{c}];
   {First[u]===First[v],TrueQ[FullSimplify[Equivalent[
     And@@Flatten[u[[2]]],And@@Flatten[v[[2]]]]]]}],
 {True,True},TestID->"signed-phase-change-transports-pole-exclusions"]

VerificationTest[
 Module[{z,expr,normal=SimplestEquation`Private`canonicalPresentation},
   expr=Piecewise[{{1/z,z!=0}},0];
   normal[expr,{{},{}},z,{}]==={expr,{{},{}},False}],
 True,TestID->"unselected-piecewise-expression-does-not-add-a-domain-hole"]
