(* Exact identities for the compact complex profiles of u''+a u-b u^3=0. *)
residual[u_,z_,a_,b_]:=D[u,{z,2}]+a u-b u^3;
energy[u_,z_,a_,b_]:=D[u,z]^2+a u^2-b u^4/2;
Get[FileNameJoin[{DirectoryName[DirectoryName[$InputFileName]],"SimplestEquation","Kernel","SimplestEquation.wl"}]];
reduce=SimplestEquation`Private`ellipticReduce;
simplify[x_]:=Module[{y=Together[TrigToExp[x]]},Cancel[reduce[Numerator[y]]/reduce[Denominator[y]]]];
p=b x^4/2-a x^2+e;
wp=WeierstrassP[z,{a^2/12+t,a^3/216-a t/6}];
wave=m D[wp,z]/(2 (wp-a/6));
checks=<|
 "discriminant"->(Expand[Discriminant[p,x]-8 b e (a^2-2 b e)^2]===0),
 "elliptic"->(simplify[energy[wave,z,a,2/m^2]-m^2 t]===0),
 "elliptic-residual"->(simplify[residual[wave,z,a,2/m^2]]===0),
 "rational"->(simplify[energy[m/z,z,0,2/m^2]]===0),
 "double-root"->(simplify[energy[m k Tanh[k z],z,2 k^2,2/m^2]]===m^2 k^4),
 "zero-energy"->(simplify[energy[m k Sec[k z],z,k^2,2/m^2]]===0),
 "linear"->(simplify[residual[c Exp[k z],z,-k^2,0]]===0)
 |>;
Print[Factor[Discriminant[p,x]]];Print[checks];
If[!And@@Values[checks],Exit[1]];

