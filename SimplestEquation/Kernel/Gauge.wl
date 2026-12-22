(* Universal Aff(1) gauge normalization for autonomous polynomial/squared auxiliary ODEs.
   Removes redundant scaling and translation parameters before calling Reduce, while
   preserving exact invertibility (zero recall loss) and storing the explicit GaugeLift. *)

Options[GaugeNormalizeProblem] = {"RiccatiSign" -> -1};

(* Check whether the ansatz relation space is invariant under q -> alpha*q + beta
   (translation + scaling) or only under q -> alpha*q (scaling). *)
ansatzGaugeInvariance[relation_, coeffs_List, w_, wPrime_, z_] := Module[
 {q, v, r, dens, polyQ, polyQV, degQ, degV, expectedMonos, degM, degK, ok},
 r = relation /. {wPrime -> v, w -> q};
 If[!FreeQ[r, z | Head[w] | _Derivative], Return["None"]];
 If[coeffs === {} || !DuplicateFreeQ[coeffs], Return["None"]];
 (* Case 1: Pure polynomial in q with all coefficients free distinct symbols. *)
 If[FreeQ[r, v] && PolynomialQ[r, q],
  degQ = Exponent[r, q];
  If[degQ >= 1 && Length[coeffs] === degQ + 1 &&
     SameQ[Sort[CoefficientList[r, q]], Sort[coeffs]],
    Return["Affine"]]];
 (* Case 2: Riemann-Roch polynomial Sum[a_i q^i, {i,0,M}] + v * Sum[b_j q^j, {j,0,K}]
    with free distinct symbols. Affine change q -> alpha*q + beta maps v -> alpha*v,
    preserving this space whenever all lower powers of q and q*v are included. *)
 If[PolynomialQ[r, {q, v}] && Exponent[r, v] === 1,
  Module[{c0 = Coefficient[r, v, 0], c1 = Coefficient[r, v, 1], l0, l1},
   l0 = If[c0 === 0, {}, CoefficientList[c0, q]];
   l1 = If[c1 === 0, {}, CoefficientList[c1, q]];
   If[l0 =!= {} && l1 =!= {} &&
      Length[l0] + Length[l1] === Length[coeffs] &&
      SameQ[Sort[Join[l0, l1]], Sort[coeffs]],
    Return["Affine"]]]];
 (* Case 3: Logarithmic derivative a0 + b0 * v/q (scale-invariant only, q = 0 fixed). *)
 If[Length[coeffs] === 2 && !FreeQ[r, v] &&
    (Together[r - coeffs[[1]] - coeffs[[2]] v/q] === 0 ||
     Together[r - coeffs[[2]] - coeffs[[1]] v/q] === 0),
  Return["Scaling"]];
 (* Case 4: Laurent polynomial Sum[c_k q^k, {k, m, M}] (scale-invariant only). *)
 If[FreeQ[r, v] && PolynomialQ[Numerator[Together[r]], q] &&
    MatchQ[Denominator[Together[r]], Power[q, _Integer?Positive] | q],
  Module[{num = Numerator[Together[r]], lNum},
   lNum = CoefficientList[num, q];
   If[Length[DeleteCases[lNum, 0]] === Length[coeffs] &&
      SameQ[Sort[DeleteCases[lNum, 0]], Sort[coeffs]],
    Return["Scaling"]]]];
 "None"
];

stripLeadingGuard[assumptions_, leading_] := Module[{clauses, kept},
 clauses = If[Head[assumptions] === And, List @@ assumptions, {assumptions}];
 kept = DeleteCases[clauses,
   Verbatim[leading != 0] | Verbatim[0 != leading] |
   Verbatim[leading > 0] | Verbatim[0 < leading] |
   Verbatim[leading < 0] | Verbatim[0 > leading]];
 If[kept === {}, True, And @@ kept]
];

GaugeNormalizeProblem[p_Association, OptionsPattern[]] := Module[
 {w = p["AuxiliaryTarget"], z = p["Variable"], wPrime, q, v, a, m, d, poly,
  auxCoeffs, lead, invMode, restAssump, freeAux, domain = p["Domain"],
  ricSign = OptionValue["RiccatiSign"], newAuxEq, newParams, invVars,
  forwardMap, liftRules, normalizedProblem, auxLeadCond},
 If[Lookup[p, "Object", None] =!= "PolynomialSEMProblem" ||
    Lookup[p, "Autonomy", None] =!= "Autonomous" ||
    MissingQ[p["Auxiliary"]] || KeyExistsQ[p["AuxiliaryInput"], "States"],
  Return[<|"Normalized" -> False, "Problem" -> p, "Reason" -> "NonAutonomousOrExplicitFlow"|>]];
 wPrime = Derivative[1][Head[w]][z];
 a = Expand[p["Auxiliary"] /. {wPrime -> v, w -> q}];
 If[!FreeQ[a, z | Head[w] | _Derivative] || !PolynomialQ[a, {q, v}],
  Return[<|"Normalized" -> False, "Problem" -> p, "Reason" -> "NonPolynomialAuxiliary"|>]];
 m = Exponent[a, v];
 If[!MemberQ[{1, 2}, m] || !NumberQ[Coefficient[a, v, m]] || Coefficient[a, v, m] === 0,
  Return[<|"Normalized" -> False, "Problem" -> p, "Reason" -> "UnsupportedAuxiliaryOrder"|>]];
 poly = Expand[(v^m - a / Coefficient[a, v, m])];
 If[!FreeQ[poly, v], Return[<|"Normalized" -> False, "Problem" -> p, "Reason" -> "MixedSlopeTerms"|>]];
 d = Exponent[poly, q];
 If[(m === 1 && d < 2) || (m === 2 && d < 3),
  Return[<|"Normalized" -> False, "Problem" -> p, "Reason" -> "DegreeTooLow"|>]];
 auxCoeffs = CoefficientList[poly, q];
 lead = Last[auxCoeffs];
 (* Require leading coefficient to be a free symbol certified nonzero by Assumptions. *)
 If[!MatchQ[lead, _Symbol] || !TrueQ[Quiet[TimeConstrained[Simplify[lead != 0, p["Assumptions"]], 0.15, False]]],
  Return[<|"Normalized" -> False, "Problem" -> p, "Reason" -> "LeadingNotFreeNonzero"|>]];
 (* Check all nonzero auxiliary coefficients are free distinct symbols absent from Original and remaining Assumptions. *)
 freeAux = DeleteCases[auxCoeffs, 0];
 restAssump = stripLeadingGuard[p["Assumptions"], lead];
 If[!MatchQ[freeAux, {__Symbol}] || !DuplicateFreeQ[freeAux] ||
    !FreeQ[{p["Original"], restAssump, p["Relation"]}, Alternatives @@ freeAux] ||
    !FreeQ[p["InputDenominators"], Alternatives @@ freeAux] ||
    Intersection[freeAux, p["Coefficients"]] =!= {},
  Return[<|"Normalized" -> False, "Problem" -> p, "Reason" -> "AuxiliaryParametersConstrained"|>]];
 (* Check ansatz invariance *)
 invMode = ansatzGaugeInvariance[p["Relation"], p["Coefficients"], w, wPrime, z];
 If[invMode === "None" || !FreeQ[restAssump, Alternatives @@ p["Coefficients"]],
  Return[<|"Normalized" -> False, "Problem" -> p, "Reason" -> "AnsatzNotGaugeInvariant"|>]];
 (* Over Reals, only allow rational gauge normalizations (odd d-1 for m=1, odd d-2 for m=2):
    Riccati (m=1, d=2) and Cubic (m=2, d=3) are 100% rational over BOTH Reals and Complexes! *)
 If[domain === Reals && ((m === 1 && EvenQ[d - 1]) || (m === 2 && EvenQ[d - 2])),
  Return[<|"Normalized" -> False, "Problem" -> p, "Reason" -> "RealNormalizationRequiresSignSplit"|>]];
 (* Require full lower coefficients for translation-killing; otherwise only scaling if subleading is 0.
    For Riccati with already-zero linear term (p0 + p2 q^2), keep scaling-only mode without reintroducing a linear term. *)
 If[invMode === "Affine" && !MatchQ[auxCoeffs, {__Symbol}],
  invMode = "Scaling"];
 (* Build canonical auxiliary polynomial *)
 Which[
  (* 1. Riccati: q' = p0 + p1 q + p2 q^2 -> Q' = K - Q^2 (Kudryashov default) or Q^2 + H *)
  m === 1 && d === 2 && invMode === "Affine",
   invVars = {Unique["K"]};
   newAuxEq = (wPrime == If[ricSign === -1, First[invVars] - w^2, w^2 + First[invVars]]);
   forwardMap = If[ricSign === -1,
     <|"Scale" -> -1/lead, "Shift" -> -auxCoeffs[[2]]/(2 lead),
       "Invariants" -> {First[invVars] -> auxCoeffs[[2]]^2/4 - auxCoeffs[[1]] lead}|>,
     <|"Scale" -> 1/lead, "Shift" -> -auxCoeffs[[2]]/(2 lead),
       "Invariants" -> {First[invVars] -> auxCoeffs[[1]] lead - auxCoeffs[[2]]^2/4}|>];
   liftRules = {auxCoeffs[[1]] -> First[invVars],
     auxCoeffs[[2]] -> 0, lead -> If[ricSign === -1, -1, 1]},

  (* 1b. Depressed Riccati: q' = p0 + p2 q^2 -> Q' = K - Q^2 or Q^2 + H (no spurious linear term!) *)
  m === 1 && d === 2 && invMode === "Scaling" && auxCoeffs[[2]] === 0,
   invVars = {Unique["K"]};
   newAuxEq = (wPrime == If[ricSign === -1, First[invVars] - w^2, w^2 + First[invVars]]);
   forwardMap = If[ricSign === -1,
     <|"Scale" -> -1/lead, "Shift" -> 0,
       "Invariants" -> {First[invVars] -> -auxCoeffs[[1]] lead}|>,
     <|"Scale" -> 1/lead, "Shift" -> 0,
       "Invariants" -> {First[invVars] -> auxCoeffs[[1]] lead}|>];
   liftRules = {auxCoeffs[[1]] -> First[invVars], lead -> If[ricSign === -1, -1, 1]},

  (* 2. Cubic squared: (q')^2 = p0 + p1 q + p2 q^2 + p3 q^3 -> 4 Q^3 - g2 Q - g3 (Affine)
     or 4 Q^3 + r Q^2 + s Q + t (Scaling) *)
  m === 2 && d === 3 && invMode === "Affine",
   invVars = {Unique["g2"], Unique["g3"]};
   newAuxEq = (wPrime^2 == 4 w^3 - invVars[[1]] w - invVars[[2]]);
   forwardMap = <|"Scale" -> 4/lead, "Shift" -> -auxCoeffs[[3]]/(3 lead),
     "Invariants" -> {
       invVars[[1]] -> auxCoeffs[[3]]^2/12 - auxCoeffs[[2]] lead/4,
       invVars[[2]] -> -auxCoeffs[[3]]^3/216 + auxCoeffs[[2]] auxCoeffs[[3]] lead/48 - auxCoeffs[[1]] lead^2/16}|>;
   liftRules = {auxCoeffs[[1]] -> -invVars[[2]], auxCoeffs[[2]] -> -invVars[[1]], auxCoeffs[[3]] -> 0, lead -> 4},

  m === 2 && d === 3 && invMode === "Scaling",
   invVars = Table[Unique["r"], {3}];
   newAuxEq = (wPrime^2 == 4 w^3 + invVars[[3]] w^2 + invVars[[2]] w + invVars[[1]]);
   forwardMap = <|"Scale" -> 4/lead, "Shift" -> 0,
     "Invariants" -> {
       invVars[[3]] -> auxCoeffs[[3]],
       invVars[[2]] -> auxCoeffs[[2]] lead/4,
       invVars[[1]] -> auxCoeffs[[1]] lead^2/16}|>;
   liftRules = {auxCoeffs[[1]] -> invVars[[1]], auxCoeffs[[2]] -> invVars[[2]], auxCoeffs[[3]] -> invVars[[3]], lead -> 4},

  (* 3. General degree-d flow (m=1, d>=2) or squared flow (m=2, d>=4) over Complexes *)
  m === 1,
   invVars = Table[Unique["k"], {If[invMode === "Affine", d - 1, d]}];
   newAuxEq = (wPrime == w^d + If[invMode === "Affine",
     Sum[invVars[[j + 1]] w^j, {j, 0, d - 2}],
     Sum[invVars[[j + 1]] w^j, {j, 0, d - 1}]]);
   forwardMap = <|"Scale" -> lead^(-1/(d - 1)), "Shift" -> If[invMode === "Affine", -auxCoeffs[[d]]/(d lead), 0]|>;
   liftRules = Join[
     Table[auxCoeffs[[j + 1]] -> If[j < Length[invVars], invVars[[j + 1]], 0], {j, 0, d - 1}],
     {lead -> 1}],

  m === 2,
   invVars = Table[Unique["r"], {If[invMode === "Affine", d - 1, d]}];
   newAuxEq = (wPrime^2 == w^d + If[invMode === "Affine",
     Sum[invVars[[j + 1]] w^j, {j, 0, d - 2}],
     Sum[invVars[[j + 1]] w^j, {j, 0, d - 1}]]);
   forwardMap = <|"Scale" -> lead^(-1/(d - 2)), "Shift" -> If[invMode === "Affine", -auxCoeffs[[d]]/(d lead), 0]|>;
   liftRules = Join[
     Table[auxCoeffs[[j + 1]] -> If[j < Length[invVars], invVars[[j + 1]], 0], {j, 0, d - 1}],
     {lead -> 1}],

  True,
   Return[<|"Normalized" -> False, "Problem" -> p, "Reason" -> "UnhandledGaugeCase"|>]
 ];
 normalizedProblem = captureEvaluatedProblem[
  <|"Residual" -> p["Original"], "Target" -> p["OriginalTarget"], "Variable" -> z,
    "Assumptions" -> restAssump, "Domain" -> domain, "InputDenominators" -> p["InputDenominators"]|>,
  <|"Equation" -> newAuxEq, "Target" -> w|>,
  <|"Relation" -> p["Relation"], "Coefficients" -> p["Coefficients"]|>];
 If[FailureQ[normalizedProblem],
  Return[<|"Normalized" -> False, "Problem" -> p, "Reason" -> normalizedProblem|>]];
 <|"Normalized" -> True, "Problem" -> normalizedProblem, "OriginalProblem" -> p,
   "GaugeMode" -> invMode, "ForwardMap" -> forwardMap, "LiftRules" -> liftRules,
   "Invariants" -> invVars, "OriginalParameters" -> freeAux,
   "EliminatedCount" -> Max[0, Length[freeAux] - Length[invVars]],
   "EliminatedParameters" -> If[Length[freeAux] > Length[invVars],
     Take[freeAux, -(Length[freeAux] - Length[invVars])], {}]|>
];
