VerificationTest[
 Module[{a,b,r,t,x,c},c=a==-r && -r==a && a+r==0 && t==r^2/4 && r^2==4t &&
    b==2/x^2 && 2/x^2==b && x!=0 && r!=0;
 Length[SimplestEquation`Private`displayClauses[c]]],
 5,TestID->"compact-guards"]

VerificationTest[
 Module[{x},SimplestEquation`Private`formulaDomainFactors[
  {Coth[x],Csch[x],Tanh[x],Sech[x],Cot[x],Csc[x],Tan[x],Sec[x]},x]===
  {Sinh[x],Cosh[x],Sin[x],Cos[x]}],True,TestID->"implicit-trig-denominators"]

VerificationTest[Module[{a,b,x,y,t},
 SimplestEquation`Private`displayGuardParts[a==0 && b!=0 && x!=0 && -(b*x)!=0 && 
   1/(Sqrt[2]*Sqrt[-b*x])!=0 && 8/b^2!=0]==={{a==0},{b!=0,x!=0}}],
 True,TestID->"combine-explicit-nonzero-factors"]

VerificationTest[Module[{a,b,x,z,c,d,v},
 v=SimplestEquation`Private`compactDisplay[b/(x+z),a==0 && -2 a/b==c && b!=0 && 8/b^2==d && d!=0,z];
 MemberQ[v[[2,1]],c==0] && MemberQ[v[[2,1]],d==8/b^2] &&
    MemberQ[v[[2,2]],b!=0] && MemberQ[v[[2,2]],x+z!=0]],
 True,TestID->"substitute-zero-with-domain"]
VerificationTest[Module[{a,b,c,z},
 SimplestEquation`Private`compactDisplay[a*z,a==b && b==c && c==2,z][[1]]===2*z],
 True,TestID->"back-substitute-definitions"]
VerificationTest[Module[{a,b,z},
 SimplestEquation`Private`compactDisplay[a*z,a^2==b,z][[1]]===a*z],
 True,TestID->"no-root-choice"]

VerificationTest[
 SimplestEquation`Private`projectGuardResult[x == I, {}, Reals],
 False, TestID->"real-projection-excludes-complex-pivot"]

VerificationTest[
 Module[{x,a,b,condition},
  condition=SimplestEquation`Private`projectGuardResult[x == a + I b, {a,b}, Reals];
  {condition/.{a->2,b->0},condition/.{a->2,b->1}}],
 {True,False}, TestID->"real-projection-preserves-pivot-reality-condition"]

VerificationTest[
 Module[{rules},
  rules=SimplestEquation`Private`presentationCoordinateRules[
    Global`semA2/z,{{Global`semA1==0,Global`semA2!=0}},{}];
  {Global`semA2/z,Global`semA1==0,Global`semA2!=0}/.rules],
 {Global`semA1/z,Global`semA2==0,Global`semA1!=0},
 TestID->"rename-formula-and-guard-with-one-bijection"]

VerificationTest[
 Module[{a,b,c,sg,paired},
  paired=SimplestEquation`Private`presentationSignMerge[a+b-c,a-b+c,sg];
  {paired/.sg->1,paired/.sg->-1}==={a+b-c,a-b+c}],
 True, TestID->"symbolic-correlated-signs"]

VerificationTest[
 Module[{a,b,c,sg},
  SimplestEquation`Private`presentationSignMerge[a+b-c,a-c+b,sg]],
 $Failed, TestID->"equal-expressions-are-not-opposite-signs"]

VerificationTest[
 Module[{x,a,b},
  Block[{SimplestEquation`Private`$semFeasibilityCache=<||>,
         SimplestEquation`Private`$semFeasibilityHits=0,
         SimplestEquation`Private`$semFeasibilityCalls=0},
   SimplestEquation`Private`verificationFeasibility[x==a,{x}];
   SimplestEquation`Private`verificationFeasibility[x==a,{x,b}];
   SimplestEquation`Private`verificationFeasibility[x==b,{x}];
   {SimplestEquation`Private`$semFeasibilityHits,SimplestEquation`Private`$semFeasibilityCalls}]],
 {1,2}, TestID->"exact-feasibility-cache-keeps-different-assumptions"]
