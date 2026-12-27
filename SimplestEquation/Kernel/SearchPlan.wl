(* Parameter-dependent dominant faces of an autonomous differential polynomial.
   A face is possible if all higher jet monomials vanish and the leading
   polynomial has a nonzero complex root (or cancels identically). *)
dominantFace[terms_, weights_, n_, order_, level_] := Module[
 {active, higher, amp, leading, coefficients, possible, guard},
 active = Pick[terms, weights, level];
 If[Length[active] < 2, Return[Nothing]];
 higher = Pick[terms, (# > level &) /@ weights, True];
 leading = Total[Function[t, Last[t] Times @@ MapThread[
    Function[{k, power}, (amp (-1)^k Pochhammer[order, k])^power],
    {Range[0, n], First[t]}]] /@ active];
 coefficients = DeleteCases[CoefficientList[Expand[leading], amp], 0];
 possible = (And @@ (# == 0 & /@ coefficients)) ||
   (Or @@ (Times @@ # != 0 & /@ Subsets[coefficients, {2}]));
 guard = Simplify[possible && (And @@ (Last[#] == 0 & /@ higher)) &&
   (Or @@ (Times @@ # != 0 & /@ Subsets[Last /@ active, {2}]))];
 If[guard === False, Nothing, <|"Order" -> order, "Guard" -> guard,
   "Amplitude" -> amp, "LeadingEquation" -> (leading == 0), "Weight" -> level|>]
];

PoleStrata[expr_, target_, z_] := Module[
 {n, jets, poly, terms, lines, orders, weights, generic},
 n = Max[Prepend[Cases[expr, Derivative[k_Integer][h_][arg_] /;
    h === Head[target] && arg === z :> k, {0, Infinity}], 0]];
 jets = Table[Unique["jet"], {n+1}];
 poly = Expand[Numerator[Together[residual[expr]]] /.
   Thread[Table[D[target, {z,k}], {k,0,n}] -> jets]];
 If[!FreeQ[poly,z] || !PolynomialQ[poly,jets], Return[Failure["UnsupportedResidual", <||>]]];
 terms = CoefficientRules[poly,jets];
 lines = ({Total[#], Range[0,n].#} &) /@ (First /@ terms);
 orders = Cases[Subtract @@@ Subsets[DeleteDuplicates[lines],{2}],
   {a_, b_} /; a != 0 && Divisible[b,a] && a b < 0 :> -b/a];
 generic = PoleBalance[expr,target,z];
 If[ListQ[generic], orders = Join[orders, Cases[Lookup[generic,"Order"], _Integer?Positive]]];
 Flatten[Table[
   weights = (#.{order,1} &) /@ lines;
   Table[dominantFace[terms,weights,n,order,level],{level,DeleteDuplicates[weights]}],
   {order,Union[orders]}]]
];

(* Reduce powers of the slope modulo v^s=P(q). *)
weightedBasis[w_, v_, s_, m_, n_] := Flatten[Table[
  Table[w^i v^j, {i,0,Floor[(n-j (m+1))/m]}], {j,0,Min[s-1,Floor[n/(m+1)]]}]];

(* At infinity the weight of w is m=s/(d-s). At zero, if P has
   multiplicity r<s, w vanishes to order s/(s-r). The two bounds on
   Laurent powers are independent. w'/w has only simple poles there. *)
poleBases[w_, v_, s_, d_, coeffs_, n_, guard_] := Module[
 {m, upper=0, lower, hasTop, zeroGuard, rows={}, logGuard},
 If[d>s,
   m=s/(d-s);
   upper=Floor[n/m];
   hasTop=AnyTrue[Range[0,s-1], Function[j,
     With[{i=(n-j (m+1))/m}, IntegerQ[i] && i>=0]]];
   If[hasTop, AppendTo[rows,{weightedBasis[w,v,s,m,n],guard,n}]]];
 logGuard=guard && (d>s || Or@@(#!=0& /@ Take[coeffs,UpTo[s]]));
 AppendTo[rows,{Table[(v/w)^i,{i,0,n}],logGuard,n}];
 Do[
   lower=Floor[n (s-r)/s];
   zeroGuard=guard && coeffs[[r+1]]!=0 && And@@(#==0& /@ Take[coeffs,r]);
   If[lower>0 && (Divisible[n (s-r),s] || (d>s && IntegerQ[n/m])),
     AppendTo[rows,{Table[w^i,{i,-lower,upper}],zeroGuard,n}]],
   {r,0,Min[d,s-1]}];
 rows
];

planRow[group_,names_] := Module[{basis=group[[1,1]],coeffs,den},
 coeffs = Table[Symbol["SimplestEquation`Private`" <>
    NestWhile[#<>"x"&, "semA"<>ToString[i], MemberQ[names,#]&]],{i,Length[basis]}];
 den = DeleteCases[DeleteDuplicates[Denominator[Together[#]] & /@ basis],1];
 <|"Relation"->coeffs.basis,"Coefficients"->coeffs,"Monomials"->basis,
   "InputDenominators"->den,"Guard"->Simplify[Or @@ group[[All,2]]],
   "Orders"->DeleteDuplicates[group[[All,3]]]|>
];

AnsatzPlan[orig_Association, aux_Association] := Module[
 {z=orig["Variable"], w=aux["Target"], q,v,s,eq,c,p,degree,strata,rows,
  slope, coeffs, assumption, flowGuard},
 If[!MatchQ[w,_Symbol[_Symbol]] || First[w]=!=z, Return[Failure["InvalidFlowTarget",<||>]]];
 slope = D[w,z];
 eq = Expand[residual[aux["Equation"]] /. {slope->v,w->q}];
 s = Exponent[eq,v];
 If[!MemberQ[{1,2},s] || !PolynomialQ[eq,{q,v}], Return[Failure["UnsupportedFlow",<||>]]];
 c = Coefficient[eq,v,s]; p = Expand[c v^s-eq];
 If[!FreeQ[c,q] || !FreeQ[p,v] || !FreeQ[{p,c},z], Return[Failure["UnsupportedFlow",<||>]]];
 degree = Exponent[p,q];
 If[degree === -Infinity, Return[{}]];
 assumption = Lookup[orig,"Assumptions",True];
 strata = PoleStrata[Lookup[orig,"Residual",Lookup[orig,"Equation"]],orig["Target"],z];
 If[FailureQ[strata], Return[strata]];
 coeffs=CoefficientList[p,q];
 rows=Flatten[Table[
   flowGuard = c != 0 && coeffs[[d+1]] != 0 && And@@(#==0& /@ Drop[coeffs,d+1]);
   If[Simplify[assumption && flowGuard]===False, {},
     Join[If[d<=s,{{{1,w},flowGuard,None}},{}],
       Flatten[Table[poleBases[w,slope,s,d,coeffs,face["Order"],flowGuard && face["Guard"]],
         {face,strata}],1]]],
   {d,degree,0,-1}],1];
 rows=Select[rows,Simplify[assumption && #[[2]]] =!= False &];
 With[{names=SymbolName /@ Cases[{orig,aux},_Symbol,Infinity,Heads->True]},
   planRow[#,names]& /@ GatherBy[rows,First]]
];
