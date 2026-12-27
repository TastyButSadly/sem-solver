(* PDE traveling-wave reduction, automatic exact total-derivative integration,
   and pole-balance-driven ansatz synthesis. *)

variationalDerivative[expr_, target_, z_] := Module[{uHead = Head[target], orders, maxOrd, jets, subs, poly},
 orders = Cases[expr, Derivative[k_Integer][h_][arg_] /; h === uHead && arg === z :> k, {0, Infinity}];
 maxOrd = Max[Prepend[orders, 0]];
 jets = Table[If[k == 0, target, Derivative[k][uHead][z]], {k, 0, maxOrd}];
 Expand[Total[Table[(-1)^k D[D[expr, jets[[k + 1]]], {z, k}], {k, 0, maxOrd}]]]
];

(* Integrate an autonomous polynomial differential expression F(U, U', ..., U^(n))
   that is an exact total derivative dG/dz via the homotopy integral
   G[U] = Integrate[Sum_{k} U^(k) * (dF/d(U^(k)))(t U), {t, 0, 1}] (modulo Euler-Lagrange).
   Actually simpler & exact for exact total derivatives: peel highest derivative term-by-term! *)
integrateTotalDerivative[expr_, target_, z_] := Module[
 {uHead = Head[target], rem = Expand[expr], antideriv = 0, orders, maxOrd, highest,
  deg, lead, prev, step, guard = 0},
 If[variationalDerivative[rem, target, z] =!= 0, Return[$Failed]];
 While[rem =!= 0 && guard < 60,
  guard++;
  orders = Cases[rem, Derivative[k_Integer][h_][arg_] /; h === uHead && arg === z :> k, {0, Infinity}];
  If[orders === {}, Return[$Failed]];
  maxOrd = Max[orders];
  highest = Derivative[maxOrd][uHead][z];
  prev = If[maxOrd === 1, target, Derivative[maxOrd - 1][uHead][z]];
  If[!PolynomialQ[rem, highest] || Exponent[rem, highest] =!= 1, Return[$Failed]];
  lead = Expand[Coefficient[rem, highest]];
  (* Integrate lead with respect to prev (exact since rem is linear in highest = prev'). *)
  If[!FreeQ[lead, highest], Return[$Failed]];
  step = Integrate[lead, prev];
  If[!FreeQ[step, _Integrate], Return[$Failed]];
  antideriv = Expand[antideriv + step];
  rem = Expand[rem - D[step, z]];
 ];
 If[rem === 0, antideriv, $Failed]
];

(* Stable parameter names across candidate runs, including when c0 or c1
   are already coefficients of the input equation. *)
waveParameterName[context_, prefix_, start_, used_] := Module[{i=start},
 While[MemberQ[used,prefix<>ToString[i]],i++];
 Symbol[context<>prefix<>ToString[i]]
];

Options[ReducePDE] = {
 "WaveParameters" -> Automatic,
 "WaveSubstitution" -> Automatic,
 "Integrate" -> Automatic,
 "MaxIntegrations" -> 2,
 "IntegrationConstants" -> Automatic,
 "Assumptions" -> True,
 "Domain" -> Complexes
};

ReducePDE[pde_, target_, odeTarget_, OptionsPattern[]] := Module[
 {uHead, vars, yHead, z, expr, waveParams, rules, reduced, intOpt, maxInt, intConsts,
  constList = {}, intCount = 0, integrated, cSym, used, context, wave, coordinate},
 If[!MatchQ[target, _Symbol[__Symbol]] || !MatchQ[odeTarget, _Symbol[_Symbol]],
  Return[Failure["InvalidTargets", <|"Target" -> target, "ODETarget" -> odeTarget|>]]];
 uHead = Head[target]; vars = List @@ target;
 yHead = Head[odeTarget]; z = First[odeTarget];
 expr = residual[pde];
 If[MatchQ[expr, _Equal], Return[Failure["InvalidEquation", <|"Equation" -> pde|>]]];
 context = Context[Evaluate[uHead]];
 used = DeleteDuplicates[Cases[{pde,target,odeTarget,OptionValue["Assumptions"],
   OptionValue["WaveParameters"],OptionValue["IntegrationConstants"],OptionValue["WaveSubstitution"]},
   symbol_Symbol :> SymbolName[symbol], {0,Infinity}, Heads->True]];
 waveParams = OptionValue["WaveParameters"];
 wave = OptionValue["WaveSubstitution"];
 If[wave =!= Automatic,
  coordinate=If[Head[wave]===Equal,
    Which[Length[wave]=!=2,$Failed,First[wave]===z,Last[wave],Last[wave]===z,First[wave],True,$Failed],
    wave];
  If[coordinate===$Failed || !FreeQ[coordinate,z|uHead|yHead],
   Return[Failure["InvalidWaveSubstitution",<|"Substitution"->wave|>]]];
  waveParams = D[coordinate,#]& /@ vars;
  If[!FreeQ[waveParams,Alternatives@@vars],
   Return[Failure["NonAffineWaveSubstitution",<|"Substitution"->wave|>]]],
  If[waveParams===Automatic,
   waveParams=If[Length[vars]===2,{1,-waveParameterName[context,"c",0,used]},
     Table[With[{parameter=waveParameterName[context,"k",i,used]},AppendTo[used,SymbolName[parameter]];parameter],
       {i,Length[vars]}]]];
  If[!ListQ[waveParams] || Length[waveParams]=!=Length[vars],
   Return[Failure["InvalidWaveParameters",<|"WaveParameters"->waveParams,"Variables"->vars|>]]];
  coordinate=waveParams.vars];
 If[AllTrue[waveParams,TrueQ[#==0]&],
   Return[Failure["ConstantWaveCoordinate",<|"Substitution"->wave|>]]];
 used=Join[used,Cases[waveParams,s_Symbol:>SymbolName[s],{0,Infinity}]];
 rules = {
  HoldPattern[Derivative[ords__Integer][h_][args__]] /; h === uHead && {args} === vars :>
    (Times @@ MapThread[Power, {waveParams, {ords}}]) * Derivative[Total[{ords}]][yHead][z],
  HoldPattern[h_[args__]] /; h === uHead && {args} === vars :> odeTarget
 };
 reduced = Expand[expr /. rules];
 If[!FreeQ[reduced, Alternatives @@ vars] || !FreeQ[reduced, uHead],
  Return[Failure["NonAutonomousPDE", <|"Residual" -> reduced|>]]];
 intOpt = OptionValue["Integrate"];
 maxInt = Which[
  intOpt === False, 0,
  IntegerQ[intOpt] && intOpt >= 0, intOpt,
  True, OptionValue["MaxIntegrations"]];
 intConsts = OptionValue["IntegrationConstants"];
 Do[
  integrated = integrateTotalDerivative[reduced, odeTarget, z];
  If[integrated === $Failed, Break[]];
  intCount++;
  cSym = If[ListQ[intConsts] && Length[intConsts] >= intCount, intConsts[[intCount]], waveParameterName[context,"c",intCount,used]];
  AppendTo[constList, cSym];
  If[Head[cSym]===Symbol,AppendTo[used,SymbolName[cSym]]];
  reduced = Expand[integrated + cSym],
  {maxInt}];
 <|"Residual" -> reduced, "Target" -> odeTarget, "Variable" -> z,
   "Assumptions" -> OptionValue["Assumptions"], "Domain" -> OptionValue["Domain"],
   "WaveSubstitution" -> (z == coordinate),
   "WaveParameters" -> waveParams,
   "IntegrationCount" -> intCount,
   "IntegrationConstants" -> constList|>
];

(* Pole-balance-driven ansatz generator supporting polynomial, Riemann-Roch cubic,
   and logarithmic derivative ansatzes. *)
auxiliaryPoleOrder[auxAssoc_Association] := Module[
 {w = auxAssoc["Target"], z, g, q, v, slope, c, deg},
 If[!MatchQ[w, _Symbol[_Symbol]] || !KeyExistsQ[auxAssoc, "Equation"], Return[Missing["Unknown"]]];
 z = First[w]; q = Unique["q"]; v = Unique["v"];
 slope = Derivative[1][Head[w]][z];
 g = Expand[residual[auxAssoc["Equation"]] /. {slope -> v, w -> q}];
 If[!PolynomialQ[g, {q, v}], Return[Missing["Unknown"]]];
 c = Coefficient[g, v, 1];
 If[c =!= 0 && FreeQ[Expand[g - c v], v],
  deg = Exponent[Expand[g - c v], q];
  Return[If[deg >= 2, <|"Order" -> 1/(deg - 1), "Kind" -> "Flow", "Degree" -> deg|>, Missing["Unknown"]]]];
 c = Coefficient[g, v, 2];
 If[c =!= 0 && FreeQ[Expand[g - c v^2], v],
  deg = Exponent[Expand[g - c v^2], q];
  Return[If[deg >= 3, <|"Order" -> 2/(deg - 2), "Kind" -> "SquaredFlow", "Degree" -> deg|>, Missing["Unknown"]]]];
 Missing["Unknown"]
];

Options[AutoAnsatz] = {"IncludeRational" -> False};

AutoAnsatz[origAssoc_Association, auxAssoc_Association, OptionsPattern[]] := Module[
 {res, target, z, balances, auxInfo, w, wPrime, orders, ansList = {}, m, monomials, coeffs},
 res = Lookup[origAssoc, "Residual", residual[Lookup[origAssoc, "Equation", 0]]];
 target = origAssoc["Target"]; z = origAssoc["Variable"]; w = auxAssoc["Target"];
 wPrime = Derivative[1][Head[w]][z];
 balances = PoleBalance[res, target, z];
 auxInfo = auxiliaryPoleOrder[auxAssoc];
 If[!ListQ[balances] || balances === {} || MissingQ[auxInfo], Return[{}]];
 orders = DeleteDuplicates[Select[Lookup[balances, "Order"], IntegerQ[#] && # > 0 &]];
 Do[
  Which[
   (* Cubic squared flow (q')^2 = P_3(q) has pole order 2; q'/q has pole order 1; q' has pole order 3. *)
   auxInfo["Kind"] === "SquaredFlow" && auxInfo["Degree"] === 3,
    If[ord === 1,
     coeffs = {Unique["a"], Unique["b"]};
     AppendTo[ansList, <|"Relation" -> coeffs[[1]] + coeffs[[2]] wPrime / w,
       "Coefficients" -> coeffs, "Monomials" -> {1, wPrime/w}, "InputDenominators" -> {w},
       "PoleOrder" -> ord, "Kind" -> "CubicLog"|>],
     (* Riemann-Roch basis L(ord * infinity) on v^2 = P_3(q):
        1, q, ..., q^Floor[ord/2], and q', q q', ..., q^Floor[(ord-3)/2] q' *)
     monomials = Join[Table[w^k, {k, 0, Floor[ord/2]}],
       If[ord >= 3, Table[w^k wPrime, {k, 0, Floor[(ord - 3)/2]}], {}]];
     coeffs = Table[Unique["a"], {Length[monomials]}];
     AppendTo[ansList, <|"Relation" -> coeffs . monomials, "Coefficients" -> coeffs,
       "Monomials" -> monomials, "PoleOrder" -> ord,
       "Kind" -> If[ord === 2, "CubicPolynomial", "CubicRiemannRoch"]|>]],
   (* General case: integer multiple m = ord / auxOrder *)
   IntegerQ[ord / auxInfo["Order"]],
    m = ord / auxInfo["Order"];
    AppendTo[ansList, Append[PolynomialAnsatz[{w}, m], "PoleOrder" -> ord]];
    If[TrueQ[OptionValue["IncludeRational"]],
     AppendTo[ansList, Append[LaurentAnsatz[w, {-m, m}], "PoleOrder" -> ord]]],
   True, Null],
  {ord, orders}];
 ansList
];
