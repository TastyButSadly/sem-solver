(* A presentation chart has a formula and a whole guard. Any rewritten
   formula must be defined wherever the original formula was defined. *)
presentationScoped[expr_] := !FreeQ[expr,
   _Piecewise | _ConditionalExpression | _Function | _Root | _Exists | _ForAll | _Pattern];

presentationPoles[expr_] := If[presentationScoped[expr], {}, DeleteDuplicates[Cases[expr,
   atom : (Power[_, _?Negative] | _Tan | _Sec | _Cot | _Csc | _Tanh | _Sech | _Coth | _Csch) :>
    With[{w = First[atom]}, Switch[Head[atom],
      Tan | Sec, Cos[w] != 0, Cot | Csc, Sin[w] != 0,
      Tanh | Sech, Cosh[w] != 0, Coth | Csch, Sinh[w] != 0,
      Power, w != 0]], {0, Infinity}]]];

orientRational[expr_, z_] := Module[{fraction, den, coefficient},
 fraction = Cancel[expr];
 den = Denominator[fraction];
 coefficient = First[DeleteCases[CoefficientList[den,z],0],1];
 If[MatchQ[coefficient,_Integer|_Rational] && coefficient < 0,
   -Numerator[fraction]/Expand[-den,z], Factor[fraction]]
];

rationalPresentation[expr_, z_] := Module[{candidate},
 If[LeafCount[expr] > 600 || !FreeQ[expr, _Real], Return[expr]];
 candidate = Together[expr];
 If[PolynomialQ[Numerator[candidate], z] && PolynomialQ[Denominator[candidate], z],
   Return[orientRational[candidate,z]]];
 If[Length[DeleteDuplicates[Cases[expr,
   (Sinh | Cosh | Coth | Csch | Tanh | Sech | Cos | Sin | Cot | Tan | Csc | Sec)[w_] /;
     !FreeQ[w,z], {0, Infinity}]]] < 2, Return[expr]];
 candidate = Factor[Cancel[TrigToExp[expr]]];
 If[LeafCount[candidate] < LeafCount[expr] &&
    FreeQ[candidate, Indeterminate | _DirectedInfinity], candidate, expr]
];

(* Reduce rational functions on a Weierstrass curve in the basis {1,Y}.
   Using the conjugate proposes a short representative. The domain check
   rejects it if rationalizing can introduce a new zero denominator. *)
rationalCurveForm[expr_] := Module[
 {pair, x, y, cubic, encode, decode, fraction, num, den, reduce, conjugate,
  candidate, newDen, quotient, original},
 pair = DeleteDuplicates[Cases[expr,
   (WeierstrassP | WeierstrassPPrime)[w_, inv : {_, _}] :> {w, inv}, {0, Infinity}]];
 If[Length[pair] != 1 || LeafCount[expr] > 1600 || !FreeQ[expr, _Real], Return[expr]];
 pair = First[pair];
 encode = {WeierstrassP @@ pair -> x, WeierstrassPPrime @@ pair -> y};
 decode = Reverse /@ encode;
 cubic = 4 x^3 - pair[[2, 1]] x - pair[[2, 2]];
 fraction = Together[expr /. encode];
 original = Denominator[fraction];
 If[!PolynomialQ[Numerator[fraction], {x, y}] || !PolynomialQ[original, {x, y}], Return[expr]];
 reduce[p_] := PolynomialRemainder[Expand[p], y^2 - cubic, y];
 {num, den} = reduce /@ {Numerator[fraction], original};
 If[den === 0, Return[expr]];
 candidate = Cancel[num/den];
 conjugate = den /. y -> -y;
 If[conjugate =!= den,
   fraction = Cancel[reduce[num conjugate]/reduce[den conjugate]];
   newDen = Denominator[fraction];
   (* For nonzero D, Dnew divides D or D^2 in the curve ring. D^2
      also handles repeated factors introduced during rationalization. *)
   If[PolynomialQ[newDen, {x, y}] && FreeQ[{newDen, original}, Indeterminate | _DirectedInfinity],
     quotient = Cancel[original^2/newDen];
     If[Denominator[quotient] =!= 1 && FreeQ[newDen,y],
       quotient = Cancel[reduce[original^2]/newDen]];
     If[Denominator[quotient] === 1 && reduce[original^2 - newDen quotient] === 0,
       candidate = fraction]]];
 candidate = candidate /. decode;
 If[FreeQ[candidate, _WeierstrassP | _WeierstrassPPrime] ||
    !FreeQ[candidate, Indeterminate | _DirectedInfinity], expr, candidate]
];

(* Constant solutions may share the same displayed value coordinate. The
   original value relation and every restriction are carried into its case.
   When possible eliminate a chart variable by an invertible linear change. *)
constantPresentation[formula_, guard_, z_, protected_, local_List, domain_] := Module[
 {name, value, pivot, slope, relation, conditions, reserved, visible, projected},
 reserved = Join[protected, SymbolName /@ constantSymbols[{formula, guard}]];
 name = NestWhile[# <> "x" &, "semValue", MemberQ[reserved, #] &];
 value = Symbol["SimplestEquation`Private`" <> name];
 pivot = If[domain =!= Complexes || presentationScoped[{formula,guard}], None, SelectFirst[local, Function[v,
   PolynomialQ[formula, v] && Exponent[formula, v] === 1 &&
   NumberQ[Coefficient[formula, v]] && Coefficient[formula, v] != 0], None]];
 relation = value == formula;
 conditions = If[pivot === None, guard && relation,
   slope = Coefficient[formula, pivot];
   guard /. pivot -> ((value - (formula /. pivot -> 0))/slope)];
 If[LeafCount[conditions] <= 150 && FreeQ[conditions, _Real] && !presentationScoped[conditions],
   visible = Union[{z,value}, Select[constantSymbols[conditions], MemberQ[protected,SymbolName[#]]&],
     constantSymbols[Select[guardAtoms[conditions], !FreeQ[#,z]&]]];
   projected = projectGuardResult[conditions, visible, domain];
   If[!FailureQ[projected], conditions = projected]];
 {value, displayGuardParts[conditions], True}
];

(* Signed coordinate changes are bijections over both supported fields.
   Search a small finite orbit, using the same map for the entire guard. *)
signedPresentation[formula_, guard_, coordinates_, z_] := Module[{maps, best, fraction, normalize},
 If[coordinates === {} || Length[coordinates] > 3 || LeafCount[formula] > 350 ||
    presentationScoped[{formula,guard}],
   Return[{formula, guard}]];
 maps = (Function[v, v -> -v] /@ #) & /@ Subsets[coordinates];
 fraction = Together[formula];
 normalize = If[FreeQ[formula,_Real] && PolynomialQ[Numerator[fraction],z] &&
   PolynomialQ[Denominator[fraction],z], Function[f,orientRational[f,z]], Identity];
 best = First[SortBy[({normalize[formula /. #], #} & /@ maps), {LeafCount[First[#]], First[#]} &]];
 {First[best], guard /. Last[best]}
];

canonicalPresentation[formula_, parts_, z_, protected_, constants_: {}, domain_: Complexes] := Module[
 {candidate, guard, nextGuard, local, coordinates},
 local = Select[presentationLocal[formula, protected], Context[#] === "SimplestEquation`Private`" &];
 guard = And @@ Flatten[parts, 1];
 If[FreeQ[formula,z], Return[constantPresentation[
   formula, guard && And @@ presentationPoles[formula], z, protected, local, domain]]];
 If[presentationScoped[formula], Return[{formula,parts,False}]];
 candidate = If[FreeQ[formula,_WeierstrassP|_WeierstrassPPrime],
   rationalPresentation[formula,z], rationalCurveForm[formula]];
 If[candidate =!= formula, guard = guard && And @@ presentationPoles[formula]];
 coordinates = Select[Union[local,constants], MatchQ[#,_Symbol] && !FreeQ[candidate,#]&];
 {candidate, nextGuard} = signedPresentation[candidate, guard, coordinates,z];
 If[candidate === formula && nextGuard === guard,
   {formula, parts, False}, {candidate, displayGuardParts[nextGuard], False}]
];
