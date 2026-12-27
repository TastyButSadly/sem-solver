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
