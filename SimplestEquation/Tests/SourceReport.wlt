VerificationTest[
 Module[{u,q,z,a0,a1,p0,p2,p,txt},
 p=SimplestEquation`CreateProblem[
 <|"Equation"->(u''[z]-2u[z]^3+2u[z]==0),"Target"->u[z],"Variable"->z,"Assumptions"->(p2!=0)|>,
 <|"Equation"->(q'[z]==p0+p2 q[z]^2),"Target"->q[z]|>,
 <|"Relation"->a0+a1 q[z],"Coefficients"->{a0,a1}|>];
 txt=SimplestEquation`ToLaTeXContent[{Append[p,"Chapter"->"I"],Append[p,"Chapter"->"II"]}];
 {StringCount[txt,"\\section*{"],StringCount[txt,"Auxiliary equation"],StringCount[txt,"(z)=C"],StringCount[txt,"q'=p_0-q^2"],StringFreeQ[txt,"p_2"]}],
 {2,2,2,2,True},TestID->"Separate-chapters-for-identical-reductions"]


VerificationTest[
 Module[{x,a,b,d,show},
 show[f_]:=SimplestEquation`Private`semFormatConstants[f,x,"y",<||>,<||>];
 {StringContainsQ[show[x^2/2-a x+b],"\\sqrt"],
 StringContainsQ[show[x^3/3-a x+b],"UV="],
 StringContainsQ[show[-x(a+b x+d x^2)],"\\mathbb C"],
 StringContainsQ[show[x/(x-1)],"\\ne0"]}],
 {True,True,True,True},TestID->"Explicit-constant-roots-and-degree-drop"]

VerificationTest[
 Module[{m,h,b,sol},
 sol=SimplestEquation`Private`odeProject[{m(m^2-100h),m^4+10000h^2+3400h m^2-b},{h}];
 With[{roots=Select[sol,FreeQ[#["Condition"],b]&],other=Select[sol,!FreeQ[#["Condition"],b]&]},
 Length[roots]===2 && Length[other]===1 &&
 Expand[Times@@((h-(h/.#["Rules"]))& /@ roots)]===Expand[h^2-b/10000] &&
 And@@(TrueQ[Simplify[Equivalent[#["Condition"],m==0]]]& /@ roots) &&
 Reduce[Xor[m(m^2-100h)==0 && m^4+10000h^2+3400h m^2==b,
 (m==0 && 10000h^2==b)||(h==(h/.First[other]["Rules"]) && First[other]["Condition"])],{m,h,b},Reals]===False]],
 True,TestID->"Projection-both-signs-and-zero"]

VerificationTest[
 Module[{x,y,a,b,bs},
 bs=SimplestEquation`Private`odeProject[{a x-b,y-x^2},{x,y},y!=0];
 FullSimplify[Resolve[ForAll[{a,b,x,y},Equivalent[a x==b&&y==x^2&&y!=0,
 Or@@Map[Function[r,r["Condition"]&&And@@(Equal@@@r["Rules"])],bs]]],Reals]]],
 True,TestID->"Projection-preserves-free-fiber-and-guard"]

VerificationTest[
 Module[{x,a,b,rows},
  rows=SimplestEquation`Private`odeProject[{a x^2+b x+1},{x}];
  {AnyTrue[rows,TrueQ[Simplify[(x/.#["Rules"])==-1/b && #["Condition"],a==0 && b!=0]]&],
   Count[rows,r_/;TrueQ[Simplify[r["Condition"],a!=0]]]}],
 {True,2},TestID->"Projection-quadratic-drops-to-linear"]

VerificationTest[
 Module[{x,y,a,b,rows},
  rows=SimplestEquation`Private`odeProject[{a x^2+2,y+x^3+b},{x,y}];
  {Length[rows],AllTrue[rows,Function[r,
    TrueQ[Simplify[({a x^2+2,y+x^3+b}/.r["Rules"])=={0,0} && r["Condition"],a!=0]]]]}],
 {2,True},TestID->"Projection-reduces-powers-and-retains-both-signs"]
