residual[True] := 0;
residual[False] := 1;
residual[e_Equal] /; Length[e] == 2 := Subtract @@ List @@ e;
residual[e_] := e;

definedSymbolQ[HoldComplete[s_Symbol]] :=
 Length[OwnValues[s]] + Length[DownValues[s]] + Length[UpValues[s]] + Length[SubValues[s]] > 0;

SetAttributes[CreateProblem, HoldAllComplete];
CreateProblem[o_Association, a_Association, r_Association] := captureProblem[HoldComplete[o, a, r]];
CreateProblem[o_, a_, r_] := Module[{eo, ea, er},
 {eo, ea, er} = {o, a, r};
 If[AssociationQ[eo] && AssociationQ[ea] && AssociationQ[er],
   captureEvaluatedProblem[eo, ea, er],
   Failure["LiteralInputsRequired", <|"Reason" -> "Pass three Associations (literal or constructed, e.g. via ReducePDE / PolynomialAnsatz)."|>]
 ]
];
CreateProblem[___] := Failure["LiteralInputsRequired", <|"Reason" -> "Use three Associations with mathematical expressions."|>];

captureEvaluatedProblem[o_Association, a_Association, r_Association] := Module[
 {cleanO, cleanR, held, denominators, extraDens, result},
 cleanO = KeyDrop[o, {"WaveSubstitution", "WaveParameters", "IntegrationCount", "IntegrationConstants", "InputDenominators"}];
 cleanR = KeyDrop[r, {"Monomials", "InputDenominators", "PoleOrder", "Kind"}];
 extraDens = Join[Lookup[o, "InputDenominators", {}], Lookup[r, "InputDenominators", {}]];
 held = HoldComplete[cleanO, a, cleanR];
 If[!FreeQ[held, Power[b_, n_] /; !IntegerQ[Unevaluated[n]] && !NumberQ[Unevaluated[b]]],
   Return[Failure["NonRationalSyntax", <||>], Module]];
 denominators = DeleteDuplicates@Join[
   extraDens,
   Cases[{cleanO, a, cleanR}, Power[b_, e_] /; !(IntegerQ[e] && e > 0) :> b, {0, Infinity}],
   Cases[{cleanO, a, cleanR}, Log[b_] :> b, {0, Infinity}]];
 result = Block[{$Assumptions = True}, normalizeProblem[cleanO, a, cleanR]];
 If[AssociationQ[result], result["InputDenominators"] = DeleteDuplicates[denominators]];
 result
];

captureProblem[held_HoldComplete] := Module[{symbols, defined, denominators, result},
 If[!FreeQ[held, Power[b_, n_] /; !IntegerQ[Unevaluated[n]] && !NumberQ[Unevaluated[b]]],
   Return[Failure["NonRationalSyntax", <||>], Module]];
 denominators=DeleteDuplicates@Join[
   Cases[held,Power[b_,e_] /; !(IntegerQ[e] && e > 0) :> HoldComplete[b],{0,Infinity}],
   Cases[held,Log[b_]:>HoldComplete[b],{0,Infinity}]];
 symbols = DeleteDuplicates[Cases[held,
   s_Symbol /; Context[s] =!= "System`" :> HoldComplete[s], {0, Infinity}, Heads -> True]];
 defined = Select[symbols, definedSymbolQ];
 If[defined =!= {}, Return[Failure["DefinedSymbols", <|"Symbols" -> defined|>], Module]];
 result=Block[{$Assumptions = True}, normalizeProblem @@ ReleaseHold[held /. HoldComplete -> List]];
 If[AssociationQ[result],result["InputDenominators"]=ReleaseHold/@denominators];result
];


(* The independent variable always appears as the argument of the target
   functions, even for an autonomous equation.  Strip only those arguments
   before deciding whether a coefficient genuinely depends on z. *)
autonomyOf[expressions_, z_, heads_] := If[
 FreeQ[expressions /. {
   (Derivative[_][h_][z] /; MemberQ[heads, h]) :> h,
   (h_[z] /; MemberQ[heads, h]) :> h}, z],
 "Autonomous", "ExplicitVariable"];

normalizeProblem[o_, a_, r_] := Catch[Module[
 {z, u, w, f, g, relation, coefficients, assumptions, domain, symbols, parameters, input},
 If[Complement[Keys[o], {"Equation", "Residual", "Target", "Variable", "Assumptions", "Domain"}] =!= {} ||
    Complement[Keys[a], {"Equation", "Target", "States", "Field", "Value", "Constraints"}] =!= {} ||
    Complement[Keys[r], {"Relation", "Coefficients", "Monomials"}] =!= {}, Throw[Failure["UnknownInputKeys", <||>]]];
 If[(KeyExistsQ[o, "Equation"] && KeyExistsQ[o, "Residual"]) ||
    (KeyExistsQ[a, "Equation"] && KeyExistsQ[a, "States"]), Throw[Failure["AmbiguousInput", <||>]]];
 If[!And @@ (KeyExistsQ[o, #] & /@ {"Target", "Variable"}) ||
    !KeyExistsQ[a, "Target"] || MissingQ[Lookup[r, "Relation"]],
   Throw[Failure["MissingInput", <||>]]];
 z = o["Variable"]; u = o["Target"]; w = a["Target"];
 If[!MatchQ[z, _Symbol] || !MatchQ[u, _Symbol[z]] || !MatchQ[w, _Symbol[z]] || Head[u] === Head[w] ||
    MemberQ[{Head[u], Head[w]}, s_Symbol /; Context[s] === "System`"],
   Throw[Failure["InvalidTargets", <||>]]];
 f = residual[Lookup[o, "Equation", Lookup[o, "Residual", Missing["Equation"]]]];
 g = If[KeyExistsQ[a, "Equation"], residual[a["Equation"]], Missing["ExplicitFlow"]];
 If[MatchQ[f, _Equal] || MatchQ[g, _Equal],
   Throw[Failure["InvalidEquation", <|"Equation" -> If[MatchQ[f, _Equal], f, g]|>]]];
 If[MissingQ[f] || (MissingQ[g] && !And @@ (KeyExistsQ[a, #] & /@ {"States", "Field", "Value"})),
   Throw[Failure["MissingEquation", <||>]]];
 relation = r["Relation"];
 coefficients = Lookup[r, "Coefficients", {}];
 assumptions = Lookup[o, "Assumptions", True]; domain = Lookup[o, "Domain", Complexes];
 If[!ListQ[coefficients] || !AllTrue[coefficients, MatchQ[#, _Symbol] &] || !DuplicateFreeQ[coefficients] ||
    !MemberQ[{Reals, Complexes}, domain] || !FreeQ[{assumptions, coefficients}, z | Head[u] | Head[w]],
   Throw[Failure["InvalidMetadata", <||>]]];
 input = {f, g, relation, assumptions, Lookup[a, "Field", {}], Lookup[a, "Constraints", {}], Lookup[a, "Value", 0]};
 If[!FreeQ[input, _Real], Throw[Failure["InexactInput", <|"Reason" -> "Use exact rational coefficients; no automatic Rationalize is performed."|>]]];
 If[!FreeQ[relation, Head[u]], Throw[Failure["ImplicitRepresentation", <||>]]];
 symbols = DeleteDuplicates[Cases[input, s_Symbol /; Context[s] =!= "System`", Infinity]];
 parameters = Complement[symbols, Join[{z, Head[u], Head[w]}, Lookup[a, "States", {}], coefficients]];
 If[!assumptionQ[assumptions, Join[parameters, coefficients]], Throw[Failure["UnsupportedAssumptions", <|"Assumptions" -> assumptions, "Variables" -> Join[parameters, coefficients]|>]]];
 <|"Object" -> "PolynomialSEMProblem",
   "Original" -> f, "OriginalTarget" -> u, "Auxiliary" -> g, "AuxiliaryTarget" -> w,
   "Variable" -> z, "Relation" -> relation, "AuxiliaryInput" -> a,
   "Coefficients" -> coefficients, "Parameters" -> parameters,
   "Assumptions" -> assumptions, "Domain" -> domain,
   "Autonomy" -> autonomyOf[{f, g, relation}, z, {Head[u], Head[w]}]|>]];

validAnsatzGeneratorQ[g_] :=
 MatchQ[g, _Symbol] ||
 MatchQ[g, (_Symbol)[_Symbol]] ||
 MatchQ[g, Derivative[_Integer?Positive][_Symbol][_Symbol]] ||
 (FreeQ[g, _Real | _Rule | _Equal | _Association | _List] && !NumberQ[g] &&
  !FreeQ[g, s_Symbol /; Context[s] =!= "System`"]);

PolynomialAnsatz[generators_List, degree_Integer?NonNegative] := Module[{powers, monomials, coefficients},
 If[generators === {} || !DuplicateFreeQ[generators] || !AllTrue[generators, validAnsatzGeneratorQ],
   Return[Failure["InvalidGenerators", <||>], Module]];
 powers = Select[Tuples[Range[0, degree], Length[generators]], Total[#] <= degree &];
 monomials = (Times @@ MapThread[Power, {generators, #}]) & /@ powers;
 coefficients = Table[Unique["coefficient"], {Length[monomials]}];
 <|"Relation" -> coefficients . monomials, "Coefficients" -> coefficients, "Monomials" -> monomials|>
];

PolynomialAnsatz[generators_, degree_] :=
 Failure["InvalidAnsatz", <|"Generators" -> generators, "Degree" -> degree|>];

LaurentAnsatz[generator_, {minDeg_Integer, maxDeg_Integer}] /; minDeg <= maxDeg := Module[
 {monomials, coefficients, dens},
 If[!validAnsatzGeneratorQ[generator], Return[Failure["InvalidGenerators", <||>], Module]];
 monomials = Table[generator^k, {k, minDeg, maxDeg}];
 coefficients = Table[Unique["coefficient"], {Length[monomials]}];
 dens = If[minDeg < 0, {generator}, {}];
 <|"Relation" -> coefficients . monomials, "Coefficients" -> coefficients,
   "Monomials" -> monomials, "InputDenominators" -> dens|>
];
LaurentAnsatz[generator_, range_] :=
 Failure["InvalidAnsatz", <|"Generator" -> generator, "Range" -> range|>];

RationalAnsatz[generator_, {numDeg_Integer?NonNegative, denDeg_Integer?NonNegative}] := Module[
 {numMon, denMon, numCoeffs, denCoeffs, denExpr},
 If[!validAnsatzGeneratorQ[generator], Return[Failure["InvalidGenerators", <||>], Module]];
 numMon = Table[generator^k, {k, 0, numDeg}];
 denMon = Table[generator^k, {k, 1, denDeg}];
 numCoeffs = Table[Unique["numCoeff"], {Length[numMon]}];
 denCoeffs = Table[Unique["denCoeff"], {Length[denMon]}];
 denExpr = 1 + If[denMon === {}, 0, denCoeffs . denMon];
 <|"Relation" -> (numCoeffs . numMon) / denExpr,
   "Coefficients" -> Join[numCoeffs, denCoeffs],
   "Monomials" -> <|"Numerator" -> numMon, "Denominator" -> Prepend[denMon, 1]|>,
   "InputDenominators" -> If[denDeg > 0, {denExpr}, {}]|>
];
RationalAnsatz[generator_, degrees_] :=
 Failure["InvalidAnsatz", <|"Generator" -> generator, "Degrees" -> degrees|>];

polynomialQ[e_, vars_List] := PolynomialQ[e, vars] &&
 AllTrue[Last /@ CoefficientRules[Expand[e], vars], TrueQ[Element[#,Algebraics]] &];
constantSymbols[e_] := DeleteDuplicates[Cases[e, s_Symbol /; Context[s] =!= "System`", {0, Infinity}]];
assumptionQ[e_, vars_] := Which[
 e === True || e === False, True,
 MemberQ[{And, Or, Not}, Head[e]], AllTrue[List @@ e, assumptionQ[#, vars] &],
 MemberQ[{Equal, Unequal, Less, Greater, LessEqual, GreaterEqual}, Head[e]], AllTrue[List @@ e, polynomialQ[#, vars] &],
 True, False];
