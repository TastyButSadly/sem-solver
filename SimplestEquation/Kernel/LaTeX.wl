(* Modular, publication-grade LaTeX generator in N. A. Kudryashov's style.
   Strictly separates embeddable content fragments (ToLaTeXContent) from
   standalone document wrappers (ToLaTeXWrapper). Works uniformly on:
   1. SolveProblem / SolutionFamilies results for arbitrary user PDEs/ODEs,
   2. ProfileUnion / ProfilePresentation results for free-parameter auxiliaries,
   3. Multi-equation benchmark batches (with optional PDE/wave provenance & groups). *)

$semGreekNames = <|
  "alpha" -> "\\alpha", "beta" -> "\\beta", "gamma" -> "\\gamma",
  "delta" -> "\\delta", "epsilon" -> "\\varepsilon", "zeta" -> "\\zeta",
  "eta" -> "\\eta", "theta" -> "\\theta", "iota" -> "\\iota",
  "kappa" -> "\\kappa", "lambda" -> "\\lambda", "mu" -> "\\mu",
  "nu" -> "\\nu", "xi" -> "\\xi", "pi" -> "\\pi", "rho" -> "\\rho",
  "sigma" -> "\\sigma", "tau" -> "\\tau", "upsilon" -> "\\upsilon",
  "phi" -> "\\varphi", "chi" -> "\\chi", "psi" -> "\\psi", "omega" -> "\\omega",
  "Gamma" -> "\\Gamma", "Delta" -> "\\Delta", "Theta" -> "\\Theta",
  "Lambda" -> "\\Lambda", "Xi" -> "\\Xi", "Pi" -> "\\Pi",
  "Sigma" -> "\\Sigma", "Phi" -> "\\Phi", "Psi" -> "\\Psi", "Omega" -> "\\Omega"
|>;

semSymbolTeX[s_Symbol, aliases_Association: <||>] := Module[{name, base, idx, texBase},
  If[KeyExistsQ[aliases, s], Return[aliases[s]]];
  name = SymbolName[s];
  If[Context[s] === "SimplestEquation`Private`" &&
     StringMatchQ[name,"semValue"~~RepeatedNull["x"]], Return["c_{0}"]];
  If[KeyExistsQ[aliases, name], Return[aliases[name]]];
  If[StringMatchQ[name,"c"~~DigitCharacter..],
    idx=StringDrop[name,1];Return["C_"<>If[StringLength[idx]===1,idx,"{"<>idx<>"}"]]];
  If[name === "z0", Return["z_0"]];
  If[KeyExistsQ[$semGreekNames, name], Return[$semGreekNames[name]]];
  (* Split trailing digits into subscript: a0 -> a_0, p12 -> p_{12} *)
  If[StringMatchQ[name, LetterCharacter .. ~~ DigitCharacter ..],
   base = StringCases[name, StartOfString ~~ l : LetterCharacter .. ~~ d : DigitCharacter .. ~~ EndOfString :> {l, d}];
   If[base =!= {},
    {base, idx} = First[base];
    texBase = Lookup[$semGreekNames, base, base];
    Return[texBase <> If[StringLength[idx] === 1, "_" <> idx, "_{" <> idx <> "}"]]]];
  (* Clean generated internal names like integration123 -> z_0, shift123 -> z_0 *)
  If[StringMatchQ[name, "shift" ~~ DigitCharacter ..], Return["z_0"]];
  If[StringMatchQ[name, "integration" ~~ DigitCharacter ..],
   Return["\\kappa_{" <> StringDrop[name, 11] <> "}"]];
  If[StringMatchQ[name, "offset" ~~ DigitCharacter ..],
   Return["\\delta_{" <> StringDrop[name, 6] <> "}"]];
  If[StringMatchQ[name, "invariant" ~~ DigitCharacter ..],
   Return["I_{" <> StringDrop[name, 9] <> "}"]];
  If[StringMatchQ[name, LetterCharacter .. ~~ "$" ~~ DigitCharacter ..],
    Return[StringReplace[name, base : LetterCharacter .. ~~ "$" ~~ idx : DigitCharacter .. :>
       base <> "_{\\$" <> idx <> "}"]]];
  If[StringLength[name] === 1, name, StringReplace[name, "_" -> "\\_"]]
];

(* These aliases preserve the index and polynomial of every Wolfram Root. *)
rootNotationTeX[formula_, reserved_List] := Module[
  {roots, groups, placeholders, replacements, aliases, variable, variableTeX,
   labels, polynomials, sets, reduced, format, head, atomTeX},
  roots = DeleteDuplicates[Cases[formula,
     r_Root /; Length[r] === 2 && MatchQ[r[[1]], _Function] && IntegerQ[r[[2]]] :> r,
     {0, Infinity}]];
  If[roots === {}, Return[Null]];
  groups = GatherBy[roots, First];
  variable = Unique["rootVariable"];
  polynomials = (First[#][[1]][variable] &) /@ groups;
  If[!AllTrue[polynomials, PolynomialQ[#, variable] && FreeQ[#, _Root | _Slot | _Function] &],
    Return[Null]];
  placeholders = Table[Unique["rootLabel"], Length[roots]];
  replacements = Thread[roots -> placeholders];
  reduced = formula /. replacements;
  If[!FreeQ[reduced, _Root] || (reduced /. Thread[placeholders -> roots]) =!= formula,
    Return[Null]];
  atomTeX = Join[reserved, StringReplace[reserved, RegularExpression["([A-Za-z]+)([0-9]+)"] -> "$1_$2"]];
  head = "\\lambda";
  labels = MapIndexed[Function[{group, position},
     ("_{" <> If[Length[groups] > 1, ToString[First[position]] <> ",", ""] <>
         ToString[#[[2]]] <> "}") & /@ group], groups];
  While[AnyTrue[Flatten[labels], Function[label,
      MemberQ[atomTeX, StringDelete[head, "\\"] <> StringDelete[label, "{" | "}"]]]],
    head = head <> "'"];
  labels = AssociationThread[Flatten[groups], (head <> # &) /@ Flatten[labels]];
  variableTeX = If[MemberQ[reserved, "xi"], "\\xi'", "\\xi"];
  aliases = Join[AssociationThread[placeholders, Lookup[labels, roots]], <|variable -> variableTeX|>];
  Block[{$semStructuralTeX = True, semAtomCache},
    semAtomCache[args___] := semAtomRender[args];
    format[expr_] := semAtomTeX[expr, Global`$$NoTarget$$, Global`$$NoVar$$, "y", aliases];
    sets = MapThread[Function[{group, polynomial},
      format[polynomial] <> " = 0,\\quad " <> variableTeX <> "\\in\\{" <>
      StringRiffle[Lookup[labels, group], ",\\; "] <> "\\}"], {groups, polynomials}];
    <|"formula_latex" -> format[reduced], "definitions_latex" -> sets|>]
];

(* Detect target function / derivative order for Kudryashov ordering. *)
semDerivInfo[expr_, targetHead_, var_] := Which[
  MatchQ[expr, targetHead[var]], {0, 1},
  MatchQ[expr, Derivative[_Integer][targetHead][var]], {expr[[0, 0, 1]], 1},
  MatchQ[expr, Power[targetHead[var], _Integer?Positive]], {0, expr[[2]]},
  MatchQ[expr, Power[Derivative[_Integer][targetHead][var], _Integer?Positive]], {expr[[1, 0, 0, 1]], expr[[2]]},
  True, {-1, 0}
];

semDerivativeTeX[targetTeX_, order_Integer] := Which[
  order === 0, targetTeX,
  1 <= order <= 3, targetTeX <> StringJoin[Table["'", {order}]],
  True, targetTeX <> "^{(" <> ToString[order] <> ")}"
];

semPDEDerivTeX[targetTeX_, {0, 0}, {_, _}] := targetTeX;
semPDEDerivTeX[targetTeX_, {nx_Integer, nt_Integer}, {xVar_, tVar_}] :=
  targetTeX <> "_{" <> StringJoin[Table[semSymbolTeX[xVar], {nx}], Table[semSymbolTeX[tVar], {nt}]] <> "}";

(* Recursive clean TeX formatter avoiding Wolfram TeXForm artifacts:
   - rational exponents formatted inline as x^{3/2}
   - coefficients always placed before dependent functions/derivatives
   - nested fractions flattened via Together *)
semAtomTeX[expr_, targetHead_, var_, targetTeX_, aliases_Association, pdeVars_: None] :=
 If[TrueQ[$semStructuralTeX],
  semAtomCache[expr,targetHead,var,targetTeX,aliases,pdeVars],
  semAtomRender[expr,targetHead,var,targetTeX,aliases,pdeVars]];

semAtomRender[expr_, targetHead_, var_, targetTeX_, aliases_Association, pdeVars_] := Module[
  {f, num, den, nTeX, dTeX, base, exp, inner, s, factors, coeffPart, depPart,
   cTeX, depTeX, sortedDeps, terms, tSign, tBody, out},
  Which[
    expr === 0, "0",
    expr === 1, "1",
    expr === -1, "-1",
    IntegerQ[expr], ToString[expr],
    MatchQ[expr, _Rational],
      With[{rn = Numerator[expr], rd = Denominator[expr]},
        If[rn < 0, "-\\frac{" <> ToString[-rn] <> "}{" <> ToString[rd] <> "}",
          "\\frac{" <> ToString[rn] <> "}{" <> ToString[rd] <> "}"]],
    expr === Pi, "\\pi",
    expr === E, "e",
    expr === I, "i",
    MatchQ[expr, C[_Integer]], "C_{" <> ToString[First[expr]] <> "}",
    Head[expr] === Symbol, semSymbolTeX[expr, aliases],
    MatchQ[expr, targetHead[var]], targetTeX,
    MatchQ[expr, Derivative[_Integer][targetHead][var]], semDerivativeTeX[targetTeX, expr[[0, 0, 1]]],
    pdeVars =!= None && MatchQ[expr, targetHead[pdeVars[[1]], pdeVars[[2]]]], targetTeX,
    pdeVars =!= None && MatchQ[expr, Derivative[_Integer, _Integer][targetHead][pdeVars[[1]], pdeVars[[2]]]],
      semPDEDerivTeX[targetTeX, List @@ expr[[0, 0]], pdeVars],
    MatchQ[expr, WeierstrassP[_, {_, _}]],
      "\\wp\\!\\left(" <> semAtomTeX[expr[[1]], targetHead, var, targetTeX, aliases, pdeVars] <> ";\\," <>
      semAtomTeX[expr[[2, 1]], targetHead, var, targetTeX, aliases, pdeVars] <> "," <>
      semAtomTeX[expr[[2, 2]], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    MatchQ[expr, WeierstrassPPrime[_, {_, _}]],
      "\\wp'\\!\\left(" <> semAtomTeX[expr[[1]], targetHead, var, targetTeX, aliases, pdeVars] <> ";\\," <>
      semAtomTeX[expr[[2, 1]], targetHead, var, targetTeX, aliases, pdeVars] <> "," <>
      semAtomTeX[expr[[2, 2]], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    MatchQ[expr, Power[_, Rational[1, 2]]],
      "\\sqrt{" <> semAtomTeX[expr[[1]], targetHead, var, targetTeX, aliases, pdeVars] <> "}",
    MatchQ[expr, Power[_, Rational[-1, 2]]],
      "\\frac{1}{\\sqrt{" <> semAtomTeX[expr[[1]], targetHead, var, targetTeX, aliases, pdeVars] <> "}}",
    MatchQ[expr, Power[_, _Integer?Negative]],
      "\\frac{1}{" <> semAtomTeX[expr[[1]]^(-expr[[2]]), targetHead, var, targetTeX, aliases, pdeVars] <> "}",
    MatchQ[expr, Power[_, _]],
      base = expr[[1]]; exp = expr[[2]];
      inner = semAtomTeX[base, targetHead, var, targetTeX, aliases, pdeVars];
      If[MatchQ[base, _Plus | _Times | _Rational | Power[_, _?Negative]] ||
         (IntegerQ[base] && base < 0),
        inner = "\\left(" <> inner <> "\\right)"];
      Which[
        MatchQ[exp, _Rational],
          inner <> "^{" <> ToString[Numerator[exp]] <> "/" <> ToString[Denominator[exp]] <> "}",
        IntegerQ[exp],
          inner <> "^{" <> ToString[exp] <> "}",
        True,
          inner <> "^{" <> semAtomTeX[exp, targetHead, var, targetTeX, aliases, pdeVars] <> "}"],
    Head[expr] === Tanh, "\\tanh\\!\\left(" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    Head[expr] === Coth, "\\coth\\!\\left(" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    Head[expr] === Sech, "\\operatorname{sech}\\!\\left(" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    Head[expr] === Csch, "\\operatorname{csch}\\!\\left(" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    Head[expr] === Sinh, "\\sinh\\!\\left(" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    Head[expr] === Cosh, "\\cosh\\!\\left(" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    Head[expr] === Tan, "\\tan\\!\\left(" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    Head[expr] === Cot, "\\cot\\!\\left(" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    Head[expr] === Sin, "\\sin\\!\\left(" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    Head[expr] === Cos, "\\cos\\!\\left(" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    Head[expr] === Exp, "e^{" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "}",
    Head[expr] === Log, "\\ln\\!\\left(" <> semAtomTeX[First[expr], targetHead, var, targetTeX, aliases, pdeVars] <> "\\right)",
    Head[expr] === Times,
      f = If[TrueQ[$semStructuralTeX], expr, Together[expr]];
      num = Numerator[f]; den = Denominator[f];
      If[den =!= 1 && !MatchQ[num, _Integer] && !IntegerQ[den],
       nTeX = semAtomTeX[num, targetHead, var, targetTeX, aliases, pdeVars];
       dTeX = semAtomTeX[den, targetHead, var, targetTeX, aliases, pdeVars];
       If[StringStartsQ[nTeX, "-"] && Head[num] =!= Plus,
         "-\\frac{" <> StringDrop[nTeX, 1] <> "}{" <> dTeX <> "}",
         If[Head[num] === Plus && StringStartsQ[nTeX, "-"],
           "\\frac{" <> nTeX <> "}{" <> dTeX <> "}",
           "\\frac{" <> nTeX <> "}{" <> dTeX <> "}"]],
       If[den =!= 1 && IntegerQ[den] && !FreeQ[num, targetHead],
        nTeX = semAtomTeX[num, targetHead, var, targetTeX, aliases, pdeVars];
        If[StringStartsQ[nTeX, "-"] && Head[num] =!= Plus,
          "-\\frac{" <> StringDrop[nTeX, 1] <> "}{" <> ToString[den] <> "}",
          If[Head[num] === Plus && StringStartsQ[nTeX, "-"],
            "-\\frac{" <> semAtomTeX[Expand[-num], targetHead, var, targetTeX, aliases, pdeVars] <> "}{" <> ToString[den] <> "}",
            "\\frac{" <> nTeX <> "}{" <> ToString[den] <> "}"]],
        factors = List @@ expr;
        If[den =!= 1,
         nTeX = semAtomTeX[num, targetHead, var, targetTeX, aliases, pdeVars];
         dTeX = semAtomTeX[den, targetHead, var, targetTeX, aliases, pdeVars];
         If[StringStartsQ[nTeX, "-"] && Head[num] =!= Plus,
           "-\\frac{" <> StringDrop[nTeX, 1] <> "}{" <> dTeX <> "}",
           If[Head[num] === Plus && StringStartsQ[nTeX, "-"],
             "-\\frac{" <> semAtomTeX[Expand[-num], targetHead, var, targetTeX, aliases, pdeVars] <> "}{" <> dTeX <> "}",
             "\\frac{" <> nTeX <> "}{" <> dTeX <> "}"]],
         (* Split numeric/parameter coefficients BEFORE dependent functions/derivatives *)
         coeffPart = Select[factors, FreeQ[#, targetHead] &];
         depPart = Select[factors, !FreeQ[#, targetHead] &];
         sortedDeps = SortBy[depPart, Function[d,
           With[{info = semDerivInfo[d, targetHead, var]},
            {If[info[[1]] > 0, 0, 1], -info[[1]], -info[[2]]}]]];
         cTeX = Which[
           coeffPart === {}, "",
           coeffPart === {-1}, "-",
           True, Module[{numC = Select[coeffPart, NumberQ], symC = Select[coeffPart, !NumberQ[#] &],
             sign = "", absNum, sNum, sSym},
             If[numC =!= {} && Times @@ numC === -1, sign = "-"; numC = {}];
             If[numC =!= {} && MatchQ[Times @@ numC, _?Negative],
              sign = "-"; absNum = -(Times @@ numC),
              absNum = If[numC === {}, 1, Times @@ numC]];
             sNum = If[absNum === 1, "", semAtomTeX[absNum, targetHead, var, targetTeX, aliases, pdeVars]];
             sSym = StringRiffle[Function[x,
               With[{tx = semAtomTeX[x, targetHead, var, targetTeX, aliases, pdeVars]},
                If[Head[x] === Plus, "\\left(" <> tx <> "\\right)", tx]]] /@ symC, "\\,"];
             sign <> sNum <> If[sNum =!= "" && sSym =!= "", "\\,", ""] <> sSym]];
         depTeX = StringRiffle[Function[x,
           With[{tx = semAtomTeX[x, targetHead, var, targetTeX, aliases, pdeVars]},
            If[Head[x] === Plus, "\\left(" <> tx <> "\\right)", tx]]] /@ sortedDeps, "\\,"];
         cTeX <> If[cTeX =!= "" && cTeX =!= "-" && depTeX =!= "", "\\,", ""] <> depTeX]]],
    Head[expr] === Plus,
      terms = List @@ expr;
      (* Order descending by derivative order, then total degree in target, then parameter simplicity *)
      If[!FreeQ[expr, targetHead],
       terms = SortBy[terms, Function[t,
         Module[{maxOrd = -1, totDeg = 0, factorsT = If[Head[t] === Times, List @@ t, {t}], dSum = 0, constQ = 0},
          Do[
           With[{inf = semDerivInfo[ft, targetHead, var]},
            If[inf[[1]] >= 0, maxOrd = Max[maxOrd, inf[[1]]]; totDeg += inf[[2]]; dSum += inf[[1]] inf[[2]]]],
           {ft, factorsT}];
          If[pdeVars =!= None,
           Cases[t, d : Derivative[_Integer, _Integer][targetHead][pdeVars[[1]], pdeVars[[2]]] :> (maxOrd = Max[maxOrd, Total[List @@ d[[0, 0]]]]; totDeg += 1; dSum += Total[List @@ d[[0, 0]]]), {0, Infinity}];
           Cases[t, targetHead[pdeVars[[1]], pdeVars[[2]]] :> (maxOrd = Max[maxOrd, 0]; totDeg += 1), {0, Infinity}]];
          constQ = If[maxOrd === -1, 1, 0];
          {constQ, -maxOrd, -totDeg, -dSum, LeafCount[t]}]]],
       terms = Reverse[SortBy[terms, Function[t,
         If[FreeQ[t, _Symbol], {-100, LeafCount[t]}, {0, -LeafCount[t]}]]]]];
      out = "";
      Do[
       tBody = semAtomTeX[t, targetHead, var, targetTeX, aliases, pdeVars];
       If[out === "",
        out = tBody,
        If[StringStartsQ[tBody, "-"],
         out = out <> " - " <> StringDrop[tBody, 1],
         out = out <> " + " <> tBody]],
       {t, terms}];
      out,
    Head[expr] === Equal,
      semAtomTeX[expr[[1]], targetHead, var, targetTeX, aliases, pdeVars] <> " = " <>
      semAtomTeX[expr[[2]], targetHead, var, targetTeX, aliases, pdeVars],
    Head[expr] === Unequal,
      semAtomTeX[expr[[1]], targetHead, var, targetTeX, aliases, pdeVars] <> " \\ne " <>
      semAtomTeX[expr[[2]], targetHead, var, targetTeX, aliases, pdeVars],
    MatchQ[expr, f_Symbol[arg_]],
      semSymbolTeX[expr[[0]], aliases] <> "(" <> semAtomTeX[expr[[1]], targetHead, var, targetTeX, aliases, pdeVars] <> ")",
    True,
      ToString[TeXForm[expr]]
  ]
];

(* Public equation formatter: canonical descending Kudryashov ordering. *)
Options[FormatEquationLaTeX] = {
  "Aliases" -> <||>,
  "TargetSymbol" -> Automatic,
  "PDEVariables" -> None,
  "NormalizeSign" -> True,
  "ClearDenominator" -> False
};

FormatEquationLaTeX[expr_, target_, var_, OptionsPattern[]] := Module[
  {raw = If[Head[expr] === Equal, Expand[Subtract @@ expr], Expand[expr]],
   tHead = If[Head[target] === Symbol, target, Head[target]],
   tTeX, aliases = OptionValue["Aliases"], pdeVars = OptionValue["PDEVariables"],
   terms, leadOrd = -1, leadTerm, numLead, coeff},
  tTeX = If[OptionValue["TargetSymbol"] === Automatic, semSymbolTeX[tHead, aliases], OptionValue["TargetSymbol"]];
  If[TrueQ[OptionValue["ClearDenominator"]],
   raw = Expand[Numerator[Together[raw]]]];
  If[TrueQ[OptionValue["NormalizeSign"]] && Head[raw] === Plus,
   terms = SortBy[List @@ raw, Function[t,
     Module[{mo = -1, td = 0},
      Cases[t, Derivative[n_Integer][tHead][var] :> (mo = Max[mo, n]; td++), {0, Infinity}];
      Cases[t, tHead[var] :> (mo = Max[mo, 0]; td++), {0, Infinity}];
      If[pdeVars =!= None,
       Cases[t, Derivative[nx_, nt_][tHead][pdeVars[[1]], pdeVars[[2]]] :> (mo = Max[mo, nx + nt]; td++), {0, Infinity}]];
      {If[mo === -1, 1, 0], -mo, -td}]]];
   leadTerm = First[terms];
   numLead = If[Head[leadTerm] === Times, Select[List @@ leadTerm, NumericQ], If[NumericQ[leadTerm], {leadTerm}, {}]];
   coeff = If[numLead === {}, 1, Times @@ numLead];
   If[TrueQ[coeff < 0], raw = Expand[-raw]]];
  semAtomTeX[raw, tHead, var, tTeX, aliases, pdeVars] <> " = 0"
];

Options[FormatConditionLaTeX] = {"Aliases" -> <||>, "TargetSymbol" -> "y"};
FormatConditionLaTeX[cond_, OptionsPattern[]] := Module[
  {aliases = OptionValue["Aliases"], clauses},
  Which[
    cond === True, "\\text{no additional restrictions}",
    cond === False, "\\text{contradictory}",
    Head[cond] === And,
      clauses = displayClauses[cond];
      StringRiffle[FormatConditionLaTeX[#, "Aliases" -> aliases] & /@ clauses, ",\\quad "],
    Head[cond] === Or,
      StringRiffle[MapIndexed[Function[{c, i},
        "\\mathrm{(" <> ToString[First[i]] <> ")}\\;" <> FormatConditionLaTeX[c, "Aliases" -> aliases]],
        List @@ cond], " \\quad\\text{or}\\quad "],
    Head[cond] === Equal,
      Module[{lhs = First[cond], rhs = Last[cond]},
       If[lhs === 0,{lhs,rhs}={rhs,lhs}];
       If[rhs === 0,
        semAtomTeX[factorDisplayEquality[lhs], Global`$$NoTarget$$, Global`$$NoVar$$, "y", aliases] <> " = 0",
        semAtomTeX[lhs, Global`$$NoTarget$$, Global`$$NoVar$$, "y", aliases] <> " = " <>
        semAtomTeX[rhs, Global`$$NoTarget$$, Global`$$NoVar$$, "y", aliases]]],
    Head[cond] === Unequal,
      semAtomTeX[First[cond], Global`$$NoTarget$$, Global`$$NoVar$$, "y", aliases] <> " \\ne " <>
      semAtomTeX[Last[cond], Global`$$NoTarget$$, Global`$$NoVar$$, "y", aliases],
    True, ToString[TeXForm[cond]]
  ]
];

(* Helper: group short equations onto display lines, break long ones cleanly. *)
semSolutionDisplay[s_String] := "\\providecommand{\\SEMsolution}[1]{#1}\n\\[ \\SEMsolution{"<>s<>"} \\]\n";
semDisplay[s_String] := "\\[ " <> s <> " \\]\n";

semGroupDefinitions[pairs_List, aliases_Association, maxLine_: 105] := Module[
  {out = "", line = {}, lhsTeX, rhsTeX, part, curLen},
  Do[
   lhsTeX = semAtomTeX[First[p], Global`$$NoTarget$$, Global`$$NoVar$$, "y", aliases];
   rhsTeX = semAtomTeX[Together[Last[p]], Global`$$NoTarget$$, Global`$$NoVar$$, "y", aliases];
   part = lhsTeX <> " = " <> rhsTeX;
   If[StringLength[part] > maxLine,
    If[line =!= {}, out = out <> semDisplay[StringRiffle[line, ",\\qquad "]]; line = {}];
    out = out <> semDisplay[lhsTeX <> " = " <> rhsTeX],
    curLen = Total[StringLength /@ line];
    If[line =!= {} && (curLen + StringLength[part] > maxLine || Length[line] >= 3),
     out = out <> semDisplay[StringRiffle[line, ",\\qquad "]]; line = {}];
    AppendTo[line, part]],
   {p, pairs}];
  If[line =!= {}, out = out <> semDisplay[StringRiffle[line, ",\\qquad "]]];
  out
];

semSystem[lines_List] := Switch[Length[lines],0,"",1,semDisplay[First[lines]],_,
 semDisplay["\\left\\{\\begin{aligned}"<>StringRiffle[("&"<>#& /@ lines),"\\\\[2pt]"]<>"\\end{aligned}\\right."]];

semFormatConstants[eq_,x_,target_,aliases_,lbl_] := Module[
 {a=Append[aliases,x->"C"],fmt,rows={},emit,walk,poly=Expand[Numerator[Together[eq]]],den=Denominator[Together[eq]],extra="",lhs=target<>"(z)=C"},
 fmt[e_]:=semAtomTeX[Factor[e],Global`$$NoTarget$$,Global`$$NoVar$$,target,a];
 emit[val_,cond_]:=AppendTo[rows,val<>If[cond==={},"",",\\quad "<>StringRiffle[cond,",\\; "]]];
 walk[f_,cond_,zero_]:=Module[{n,b,c,d,h,k,p,q,guard,base=If[zero,"0,\\; ",""]},
   If[f===0,Return[emit["C\\in\\mathbb C",cond]]];
   n=Exponent[f,x];b=Coefficient[f,x,n];
   If[n===0,If[zero,emit["C=0",If[NumberQ[b],cond,Append[cond,StringTrim[fmt[b],StartOfString~~"-"]<>"\\ne0"]]]];
    If[!NumberQ[b],emit["C\\in\\mathbb C",Append[cond,StringTrim[fmt[b],StartOfString~~"-"]<>"=0"]]];Return[]];
   If[Coefficient[f,x,0]===0,Return[walk[Cancel[f/x],cond,True]]];
   guard=If[NumberQ[b],cond,Append[cond,StringTrim[fmt[b],StartOfString~~"-"]<>"\\ne0"]];
   c=Coefficient[f,x,0];d=Coefficient[f,x,1];
   Switch[n,
    1,emit["C="<>base<>fmt[-c/b],guard],
    2,emit["C="<>base<>If[d===0,"",fmt[-d/(2b)]]<>"\\pm\\sqrt{"<>fmt[(d^2-4b c)/(4b^2)]<>"}",guard],
    3,h=-Coefficient[f,x,2]/(3b);k=Expand[f/.x->x+h];
      p=Cancel[-Coefficient[k,x,1]/(3b)];q=Cancel[-Coefficient[k,x,0]/(2b)];
      emit["C="<>base<>If[h===0,"",fmt[h]<>"+"]<>"U+V",guard];
      extra=semDisplay["U^3="<>fmt[q]<>"+\\sqrt{"<>fmt[q^2-p^3]<>"},\\qquad V^3="<>fmt[q]<>"-\\sqrt{"<>fmt[q^2-p^3]<>"},\\qquad UV="<>fmt[p]]<>
       If[Lookup[lbl,"ConstHead",""]==="Постоянные решения.","Берутся все пары $(U,V)\\in\\mathbb C^2$, удовлетворяющие трём равенствам.\\par","Take all pairs $(U,V)\\in\\mathbb C^2$ satisfying the three equations.\\par"],
    _,emit[fmt[f]<>"=0",guard]];
   If[!NumberQ[b],walk[Expand[f-b x^n],Append[cond,StringTrim[fmt[b],StartOfString~~"-"]<>"=0"],zero]]];
 If[!PolynomialQ[poly,x]||!NumberQ[den]||Exponent[poly,x]>3,
   Return[semSolutionDisplay[lhs<>",\\qquad "<>fmt[poly]<>"=0"<>If[NumberQ[den],"",",\\quad "<>fmt[den]<>"\\ne0"]]]];
 walk[poly,{},False];
 If[rows==={},Return[semDisplay[target<>"(z)\\in\\varnothing"]]];
 semSolutionDisplay[lhs<>",\\qquad "<>If[Length[rows]===1,First[rows],semSystemInlineRoots[rows]]]<>extra];

semSystemInlineRoots[rows_] := "\\begin{gathered}"<>StringRiffle[rows,"\\\\[2pt]"]<>"\\end{gathered}";

semTextLabels[lang_String] := If[ToLowerCase[lang] === "ru",
  <|"ReportTitle" -> "Точные решения нелинейных ОДУ методом простейших уравнений",
    "Notation" -> "{\\raggedright Пусть $w=z-z_0$, где $z_0$ — произвольная комплексная постоянная. Свободные постоянные принимают комплексные значения с учётом указанных ограничений. $A_i$ и $L$ — коэффициенты профиля, $C$ — значение постоянного решения. В каждом решении обозначения задаются заново. Коэффициенты постоянны по $z$. Если задан квадрат коэффициента, берутся оба корня с учётом всех условий. Для $q'=p_0-q^2$ при невещественном $p_0\\ne0$ используют строку для $p_0>0$ с комплексным квадратным корнем. При $p_0>0$ допустима также замена $\\tanh$ на $\\coth$. Штрих у $W$ означает производную по $w$. Формулы действуют при тех $z$, где все функции конечны и знаменатели отличны от нуля. Все строки системы выполняются одновременно. Из систем, разделённых словом «или», выбирают одну.\\par}",
    "AuxTableHead" -> "Вспомогательное уравнение",
    "ConstantsCol" -> "Константы",
    "TypeName" -> <|"Riccati" -> "Риккати", "Cubic" -> "Кубическое", "Quartic" -> "Квартика", "Mixed" -> "Смешанное", "Log" -> "Логарифмическое", "Bernoulli" -> "Бернулли"|>,
    "FamilyTitle" -> <|"Riccati" -> "Семейство Риккати", "Cubic" -> "Кубическое семейство", "Quartic" -> "Семейство квартики", "Mixed" -> "Смешанное семейство", "Log" -> "Логарифмическое семейство", "Bernoulli" -> "Семейство Бернулли"|>,
    "FamilyWord" -> "семейство",
    "HypLabel" -> "Гиперболическое решение (также $\\coth$ вместо $\\tanh$):",
    "TrigLabel" -> "Тригонометрическое решение (также $\\cot$ вместо $\\tan$):",
    "RatLabel" -> "Рациональное решение:",
    "EllipticLabel" -> "Эллиптическое решение:",
    "DegHypLabel" -> "Вырожденное гиперболическое решение:",
    "DegRatLabel" -> "Вырожденное рациональное решение:",
    "QuarticLabel" -> "Эллиптическое решение:",
    "QuarticSquareNote" -> "При $(s, 4t - r^2) = (0, 0)$ полином справа является полным квадратом и сводится к семейству Риккати.",
    "CondShort" -> "Условие:",
    "Defs" -> "Определения:",
    "Conds" -> "Условия применимости.",
    "NoExtra" -> "дополнительных ограничений нет",
    "ChooseCase" -> "Выполняется один из следующих случаев:",
    "ConstHead" -> "Постоянные решения.",
    "EveryConst" -> "Любая константа $y(z) = X$ является решением.",
    "ConstWhere" -> "где",
    "EqSingular" -> "Уравнение",
    "EqPlural" -> "Уравнения",
    "AndWord" -> " и "|>,
  <|"ReportTitle" -> "Exact Solutions of Nonlinear ODEs by the Simplest Equation Method",
    "Notation" -> "Notation: $w = z - z_0$, where $z_0$ is an arbitrary shift constant (take real $z_0$ for real solutions). Ansatz amplitudes are eliminated in favour of the original ODE parameters wherever exact.",
    "AuxTableHead" -> "Auxiliary equation",
    "ConstantsCol" -> "Constants",
    "TypeName" -> <|"Riccati" -> "Riccati", "Cubic" -> "Cubic", "Quartic" -> "Quartic", "Mixed" -> "Mixed", "Log" -> "Logarithmic", "Bernoulli" -> "Bernoulli"|>,
    "FamilyTitle" -> <|"Riccati" -> "Riccati family", "Cubic" -> "Cubic family", "Quartic" -> "Quartic family", "Mixed" -> "Mixed family", "Log" -> "Logarithmic family", "Bernoulli" -> "Bernoulli family"|>,
    "FamilyWord" -> "family",
    "HypLabel" -> "Hyperbolic solution (also $\\coth$ in place of $\\tanh$):",
    "TrigLabel" -> "Trigonometric solution (also $\\cot$ in place of $\\tan$):",
    "RatLabel" -> "Rational solution:",
    "EllipticLabel" -> "Elliptic solution:",
    "DegHypLabel" -> "Degenerate hyperbolic solution:",
    "DegRatLabel" -> "Degenerate rational solution:",
    "QuarticLabel" -> "Elliptic solution:",
    "QuarticSquareNote" -> "When $(s, 4t - r^2) = (0, 0)$, the quartic is a perfect square and reduces to the Riccati family.",
    "CondShort" -> "Condition:",
    "Defs" -> "Definitions:",
    "Conds" -> "Parameter conditions:",
    "NoExtra" -> "no additional restrictions",
    "ChooseCase" -> "Choose one of the following cases:",
    "ConstHead" -> "Constant solutions.",
    "EveryConst" -> "Every constant $y(z) = X$ is a solution.",
    "ConstWhere" -> "with",
    "EqSingular" -> "Equation",
    "EqPlural" -> "Equations",
    "AndWord" -> " and "|>];

semFormatProvenanceTable[groups_Association, odeId_, secondType_String, labels_Association] := Module[
  {secondKey, colKeys, typeNames = labels["TypeName"], rows, cnts, rowStr, tName,
   keyName, flowTeX, vals},
  secondKey = StringTake[secondType, 1];
  colKeys = {{"R"}, {secondKey}, {"K"}};
  rows = {{"riccati", "q' = P_2(q)", "Riccati"}, {"cubic", "(q')^2 = P_3(q)", "Cubic"}, {"quartic", "(q')^2 = P_4(q)", "Quartic"}};
  cnts[name_] := Module[{lst = Lookup[groups, name, {}], map = <||>, forms, alts},
    Do[
      forms = Lookup[item, "Forms", {}];
      alts = Length[Lookup[item, "Alternatives", {}]];
      map[forms] = Lookup[map, Key[forms], 0] + alts,
      {item, lst}];
    map];
  rowStr = Map[Function[spec,
    Module[{cMap = cnts["ode-" <> ToString[odeId] <> "-" <> spec[[1]]]},
      vals = Map[With[{n = Lookup[cMap, Key[#], 0]}, If[n > 0, ToString[n], "---"]] &, colKeys];
      Lookup[typeNames, spec[[3]], spec[[3]]] <> " $" <> spec[[2]] <> "$ & " <> StringRiffle[vals, " & "] <> " \\\\"]],
    rows];
  "\\begin{center}\\small\\begin{tabular}{lrrr}\\hline\n" <>
    labels["AuxTableHead"] <> " & 1. " <> Lookup[typeNames, "Riccati", "Riccati"] <>
    " & 2. " <> Lookup[typeNames, secondType, secondType] <>
    " & " <> labels["ConstantsCol"] <> " \\\\\\hline\n" <>
    StringRiffle[rowStr, "\n"] <> "\n\\hline\\end{tabular}\\end{center}\n"
];

(* Render a single ProfilePresentation chart clearly: explicit solution(s) -> definitions -> parameter conditions. *)
semProjectedTeX[br_,union_,aliases_,opts_] := Module[
 {names=aliases,q,v,h,fmt,cond,body,flow,free,ru=opts["Language"]==="ru",a,b,c,expr,
  aux,defs={},sub={},note="",amp,idx,energy,den,sg,clauses,pair,other,cut,domain=""},
 {q,v}=union["States"];
 fmt[e_]:=semAtomTeX[e,Global`$$NoTarget$$,Global`$$NoVar$$,opts["TargetSymbol"],names];
 flow=br["Flow"];free=br["Remaining"];expr=br["Profile"];
 cond=br["Condition"]&&br["Domain"];
 idx=First@Select[Range[2,Length[names]+3],!MemberQ[Values[names],"C_"<>ToString[#]]&];
 names=Join[names,AssociationThread[free,Table["C_{"<>ToString[idx+k-1]<>"}",{k,Length[free]}]]];
 If[TrueQ[br["Squared"]],
  {a,b,c}={Coefficient[flow,q,2],Coefficient[flow,q,1],Coefficient[flow,q,0]};
  If[Exponent[flow,q]===3,
    aux=If[a===0,"W","\\left(W-("<>fmt[a/12]<>")\\right)"];
    defs={a^2/12-b,-a^3/216+a b/12-c};
    Do[If[MemberQ[free,defs[[k]]],names=Append[names,defs[[k]]->("g_"<>ToString[1+k])]],{k,2}],
    amp=Coefficient[expr,q,1];
    If[Length[free]===1 && c===First[free] && NumericQ[amp] && amp=!=0 && Expand[expr-amp q]===0 &&
       FreeQ[{a,b},c] && NumberQ[amp^2],
      energy=Unique["energyConstant"];names=Append[names,energy->fmt[c]];
      sub={c->energy/amp^2};free={energy};c=energy/amp^2;
      note=If[ru,"\\par Постоянная интегрирования $","\\par Integration constant $"]<>fmt[energy]<>"\\in\\mathbb C$.\\par"];
    sg[x_]:=If[x===0,"",If[Head[x]===Plus,"+\\left("<>fmt[x]<>"\\right)",If[StringStartsQ[fmt[x],"-"],"","+"]<>fmt[x]]];
    den="\\pm W'"<>sg[b/4];
    aux="\\left(\\frac{2(W"<>sg[-a/12]<>")^2"<>sg[-c/2]<>"}{"<>den<>"}\\right)";
    defs={c+a^2/12,a c/6-b^2/16-a^3/216}];
  names=Join[names,<|q->aux,v->"W'"|>],
  h=flow/.q->0;
  names=Append[names,q->If[h===0,"\\left(1/w\\right)","\\mathcal R\\!\\left(w,"<>fmt[h]<>"\\right)"]]];
 body=semSolutionDisplay[opts["TargetSymbol"]<>"(z)="<>fmt[expr]];
 If[free=!={} && note==="",
  note=If[ru,"\\par Свободно задаём ","\\par Choose "]<>"$"<>StringRiffle[fmt/@free,", "]<>"\\in\\mathbb C$"<>
   If[ru," с учётом условий ниже.\\par"," subject to the conditions below.\\par"]];
 If[br["Squared"],
  body=body<>semSystem[DeleteCases[MapIndexed[Function[{e,k},With[{n="g_"<>ToString[1+First[k]]},If[fmt[e]===n,"",n<>"="<>fmt[e]]]],defs],""]]<>
  semDisplay["W(w)=\\begin{cases}\\wp(w;g_2,g_3),&g_2^3\\ne27g_3^2,\\\\ \\lambda+3\\lambda/\\sinh^2(\\sqrt{3\\lambda}w),&g_2^3=27g_3^2,\\ g_2\\ne0,\\ \\lambda=-3g_3/(2g_2),\\\\1/w^2,&g_2=g_3=0.\\end{cases}"]];
 cond=cond/.sub;
 If[Length[free]===1,With[{u=First[free]},
   cond=cond/.HoldPattern[Unequal[l_,r_]]:>With[{d=Expand[l-r]},
    If[PolynomialQ[d,u] && Exponent[d,u]===1 && NumberQ[Coefficient[d,u,1]],
      u!=Cancel[-(d/.u->0)/Coefficient[d,u,1]],l!=r]]]];
 If[sub=!={},
  clauses=If[Head[cond]===And,List@@cond,{cond}];
  pair=SelectFirst[clauses,Function[t,Head[t]===Or && Length[t]===2 &&
    AllTrue[List@@t,Head[#]===Unequal&&Length[#]===2&] &&
    Count[List@@t,z_/;First[z]===energy]===1 &&
    Count[List@@t,z_/;FreeQ[z,energy]]===1],None];
  If[pair=!=None,
   other=SelectFirst[List@@pair,FreeQ[#,energy]&];
   cut=Last[SelectFirst[List@@pair,First[#]===energy&]];
   domain=semDisplay[fmt[energy]<>"\\in\\begin{cases}\\mathbb C,& "<>FormatConditionLaTeX[other,"Aliases"->names]<>
    ",\\\\[3pt]\\mathbb C\\setminus\\left\\{"<>fmt[cut]<>"\\right\\},& "<>FormatConditionLaTeX[Equal@@other,"Aliases"->names]<>".\\end{cases}"];
   cond=And@@DeleteCases[clauses,pair];
   note=If[ru,"\\par Допустимые значения постоянной интегрирования","\\par Admissible values of the integration constant"]<>domain]];
 body=body<>note;
 If[cond=!=True || StringQ[den],body=body<>If[ru,"\\par\\textit{Условия применимости.}","\\par\\textit{Conditions.}"]<>
   semSystem[Join[If[cond===True,{},StringReplace[FormatConditionLaTeX[#,"Aliases"->names],"\\text{or}"->If[ru,"\\text{или}","\\text{or}"]]& /@ If[Head[cond]===And,List@@cond,{cond}]],If[StringQ[den],{den<>"\\ne0"},{}]]]];
 body];

semFormatProfileChart[chart_Association, union_Association, aliases_Association, opts_Association] := Module[
  {typ = chart["Type"], profile = chart["Profile"], qSym, vSym, wSym = Symbol["w"],
   ricSign = Lookup[union, "RiccatiSign", -1], kSym, hSym, rSym, sSym, tSym, gSym, jSym,
   invList = Lookup[union, "FlowInvariants", {}], body = "", nzFactors, scaleRels,
   defs, odeParams, paramDefs, ansatzDefs, cases, zeroReachable, qSlot, vSlot,
   pTeX, hypTeX, trigTeX, zSub, targetTeX, scalePolys, lbl = semTextLabels[Lookup[opts, "Language", "en"]]},
  {qSym, vSym} = union["States"];
  targetTeX = Lookup[opts, "TargetSymbol", "y"];
  odeParams = Lookup[union, "ODEParameters", {}];
  scaleRels = Lookup[chart, "ScaleRelations", {}];
  defs = Lookup[chart, "Definitions", {}];
  ansatzDefs = Select[defs, !MemberQ[odeParams, First[#]] &];
  paramDefs = Select[defs, MemberQ[odeParams, First[#]] &];
  With[{sub=Select[paramDefs,Complement[constantSymbols[Last[#]],odeParams]==={}&]},
   profile=profile/.sub;
   ansatzDefs=ansatzDefs/.sub;
   paramDefs=(First[#]->(Last[#]/.sub)& /@ paramDefs)];
  nzFactors = Lookup[chart, "NonzeroFactors", {}];
  cases = Lookup[chart, "Cases", {}];
  zeroReachable = TrueQ[Lookup[chart, "ZeroRegimeReachable", True]];

  (* Only unconditional, single-valued definitions can be inlined across cases. *)
  Module[{short,replace},
   short=Select[ansatzDefs,Head[First[#]]===Symbol && LeafCount[Last[#]]<=12 &&
     FreeQ[Last[#],First[#]] && FreeQ[Denominator[Together[Last[#]]],_Symbol] &];
   replace[x_]:=Nest[ReplaceAll[#,short]&,x,Length[short]];
   profile=replace[profile];
   ansatzDefs=(First[#]->replace[Last[#]]& /@ ansatzDefs);
   paramDefs=(First[#]->replace[Last[#]]& /@ paramDefs);
   cases=DeleteCases[#,0]& /@ replace[cases];
   nzFactors=Select[replace[nzFactors],!NumberQ[#]||#===0&];
   {rSym,sSym,tSym}=replace[invList[[2;;4]]];
  ];
  Module[{ru=Lookup[opts,"Language","en"]==="ru",fmt,sym,system,apply,wn,kn,gs,js,rt,st,tt,lambda,rows,sign,limits,discRequired},
   fmt[e_]:=semAtomTeX[e,Global`$$NoTarget$$,Global`$$NoVar$$,targetTeX,aliases];
   sym[x_]:=semSymbolTeX[x,aliases];
   apply[text_,slope_:""]:=StringReplace[fmt[profile/.{qSym->Symbol["SEMQUARTICSLOT"],vSym->Symbol["SEMSLOPE"]}],
    {"SEMQUARTICSLOT"->("\\left("<>text<>"\\right)"),"SEMSLOPE"->slope}];
   system[pairs_]:=semSystem[(fmt[First[#]]<>"="<>fmt[Together[Last[#]]]& /@ pairs)];
   limits=TrueQ[Lookup[opts,"IncludeDegenerateLimits",True]];
   Which[
    typ==="Riccati",
    kSym=SelectFirst[invList,!FreeQ[chart["Flow"],#]&,Symbol["K"]];
    kn=sym[kSym]; sign=-ricSign;
    rows={fmt[profile/.qSym->sign Sqrt[kSym] Tanh[Sqrt[kSym] wSym]]<>", & "<>kn<>"\\ne 0"};
    If[TrueQ[Lookup[opts,"IncludeRealRegimes",True]],
      rows={fmt[profile/.qSym->sign Sqrt[kSym] Tanh[Sqrt[kSym] wSym]]<>", & "<>kn<>">0",fmt[profile/.qSym->-sign Sqrt[-kSym] Tan[Sqrt[-kSym] wSym]]<>", & "<>kn<>"<0"}];
    If[zeroReachable,AppendTo[rows,fmt[profile/.qSym->sign/wSym]<>", & "<>kn<>"=0"]];
    body=body<>semSolutionDisplay[targetTeX<>"(z)="<>If[Length[rows]>1,"\\begin{cases}"<>StringRiffle[rows,"\\\\[4pt]"]<>"\\end{cases}",StringReplace[First[rows],", & "->",\\qquad "]]],
    MemberQ[{"Quartic","Odd"},typ],
    rt=fmt[rSym/12];st=fmt[sSym/4];tt=fmt[tSym/2];
    body=semSolutionDisplay[targetTeX<>"(z)="<>apply["\\frac{2(W"<>If[rSym===0,"","-("<>rt<>")"]<>")^2"<>If[tSym===0,"","-("<>tt<>")"]<>"}{\\pm W'"<>If[sSym===0,"","+("<>st<>")"]<>"}"]]<>
     semSystem[{"g_2="<>fmt[tSym+rSym^2/12],"g_3="<>fmt[rSym tSym/6-sSym^2/16-rSym^3/216]}];
    gs="g_2";js="g_3",
    typ==="Log",
    rt=fmt[rSym/12];
    gs="g_2";js="g_3";
    body=semSolutionDisplay[targetTeX<>"(z)="<>apply[If[rSym===0,"W","W-("<>rt<>")"],"W'"]]<>
      semSystem[{"g_2="<>fmt[rSym^2/12-sSym],"g_3="<>fmt[-rSym^3/216+rSym sSym/12-tSym],"W\\ne "<>rt}],
    MemberQ[{"Cubic","Mixed"},typ],
    {gs,js}=sym/@invList[[5;;6]];
    body=semSolutionDisplay[targetTeX<>"(z)="<>apply["W","W'"]],
    True,body=semSolutionDisplay[targetTeX<>"(z)="<>fmt[profile]]];
   If[StringQ[gs],
    discRequired=AnyTrue[nzFactors,Function[f,With[{ratio=Cancel[f/(invList[[5]]^3-27 invList[[6]]^2)]},NumberQ[ratio]&&ratio=!=0]]];
    rows={"\\wp(w;"<>gs<>","<>js<>"), & "<>gs<>"^3\\ne27"<>js<>"^2"};
    If[limits&&!discRequired,
     AppendTo[rows,"\\lambda+\\frac{3\\lambda}{\\sinh^2(\\sqrt{3\\lambda}\\,w)}, & \\begin{aligned}&"<>gs<>"^3=27"<>js<>"^2,\\\\&"<>gs<>"\\ne0,\\\\&\\lambda=-\\frac{3"<>js<>"}{2"<>gs<>"}\\end{aligned}"];
     AppendTo[rows,"1/w^2, & "<>gs<>"="<>js<>"=0"]];
    body=body<>semDisplay["W(w)="<>If[Length[rows]>1,"\\begin{cases}"<>StringRiffle[rows,"\\\\[4pt]"]<>"\\end{cases}",StringReplace[First[rows],", & "->",\\qquad "]]]];
   If[scaleRels=!={}||ansatzDefs=!={},body=body<>If[ru,"\\par\\textit{Коэффициенты.}","\\par\\textit{Coefficients.}"]<>system[Join[scaleRels,ansatzDefs]]]];
  (* Parameter conditions block (strip discriminant guard already listed right under (a) for Cubic/Mixed/Log) *)
  If[paramDefs=!={}||nzFactors=!={}||!MemberQ[cases,{}]||MemberQ[{"Quartic","Odd"},typ],body = body <> "\\noindent\\textit{" <> lbl["Conds"] <> "}"];
  Module[{guards = (semAtomTeX[#, Global`$$NoTarget$$, Global`$$NoVar$$, targetTeX, aliases] <> " \\ne 0" &) /@
      Select[nzFactors,Function[f,!MemberQ[{"Cubic","Mixed","Log"},typ]||!NumberQ[Cancel[f/(invList[[5]]^3-27 invList[[6]]^2)]]]]},
   If[MemberQ[{"Quartic","Odd"},typ],
    AppendTo[guards,"("<>semSymbolTeX[invList[[3]],aliases]<>",4"<>semSymbolTeX[invList[[4]],aliases]<>"-"<>semSymbolTeX[invList[[2]],aliases]<>"^2)\\ne(0,0)"]];
   body=body<>semSystem[Join[guards,(FormatConditionLaTeX[First[#]==Last[#],"Aliases"->aliases]& /@ paramDefs)]]];
  (* Filter out scale equations already shown above *)
  scalePolys = (Numerator[Together[#[[1]] - #[[2]]]] &) /@ scaleRels;
  cases = Map[Function[branch,
    Select[branch, Function[eq,
      !AnyTrue[scalePolys, Function[sp, sp =!= 0 && NumberQ[Cancel[eq / sp]]]]]]], cases];
  cases=DeleteDuplicates[Map[Function[branch,Select[branch,Function[e,
    !AnyTrue[DeleteCases[branch,e],Function[g,g=!=0&&!NumberQ[Cancel[e/g]]&&PolynomialQ[Cancel[e/g],Variables[{e,g}]]]]]]],cases]];
  cases=Select[cases,Function[c,!AnyTrue[cases,Function[d,Length[d]<Length[c]&&SubsetQ[c,d]]]]];
  If[!MemberQ[cases,{}],
   If[Length[cases]>1,body=body<>If[opts["Language"]==="ru","\\par Дополнительно должна выполняться одна из систем.","\\par Also impose one of the following systems."]];
   body=body<>StringRiffle[Map[Function[branch,semSystem[(semAtomTeX[Factor[#],Global`$$NoTarget$$,Global`$$NoVar$$,targetTeX,aliases]<>"=0"& /@ branch)]],cases],
    If[Lookup[opts,"Language","en"]==="ru","\\centerline{или}","\\centerline{or}"]]];
  Module[{sub,ode},
   sub=Select[paramDefs,Complement[constantSymbols[Last[#]],odeParams]==={}&];
   If[sub=!={},
    ode=union["Original"]/.sub;
    If[ode=!=union["Original"]&&FreeQ[ode,Alternatives@@(First/@sub)],
     body=body<>If[opts["Language"]==="ru","\\par Уравнение после подстановки параметров","\\par After parameter substitution"]<>
       semDisplay[FormatEquationLaTeX[ode,union["Target"],union["Variable"],"Aliases"->aliases,"TargetSymbol"->targetTeX]]]]];
  body
];

(* Render a SolveProblem / SolutionFamilies result (arbitrary user PDE/ODE). *)
semFormatSolveResult[result_Association, opts_Association] := Module[
  {prob = Lookup[result, "Problem", <||>], aliases = Lookup[opts, "Aliases", <||>],
   meta = Lookup[opts, "Metadata", <||>], u, uHead, z, targetTeX, out = "", fams,
   auxEq, rel, auxTarget, auxHead, auxTeX, f, form, cond, domC, realC, status},
  If[prob === <||>, Return["% Empty SolveProblem result\n"]];
  u = prob["OriginalTarget"]; uHead = Head[u]; z = prob["Variable"];
  auxTarget = prob["AuxiliaryTarget"]; auxHead = Head[auxTarget];
  targetTeX = Lookup[opts, "TargetSymbol", semSymbolTeX[uHead, aliases]];
  auxTeX = Lookup[opts, "AuxiliarySymbol", If[auxHead === uHead, "Q", semSymbolTeX[auxHead, aliases]]];
  If[KeyExistsQ[meta, "Title"],
   out = out <> "\\section*{" <> meta["Title"] <> "}\n"];
  If[KeyExistsQ[meta, "OriginalPDE"],
   out = out <> "\\noindent\\textit{Equation.}\n" <>
     semDisplay[FormatEquationLaTeX[meta["OriginalPDE"], Head[Lookup[meta, "PDETarget", u]],
       Lookup[meta, "PDEVariables", {Symbol["x"], Symbol["t"]}][[1]],
       "PDEVariables" -> Lookup[meta, "PDEVariables", None], "Aliases" -> aliases]]];
  If[KeyExistsQ[meta, "WaveSubstitution"],
   out = out <> "\\noindent\\textit{Reduction.} " <> meta["WaveSubstitution"] <> "\n"];
  out = out <> "\\noindent\\textit{Reduced ODE.}\n" <>
    semDisplay[FormatEquationLaTeX[prob["Original"], u, z, "TargetSymbol" -> targetTeX, "Aliases" -> aliases, "ClearDenominator" -> True]];
  If[!MissingQ[prob["Auxiliary"]],
   out = out <> "\\noindent\\textit{Auxiliary equation.}\n" <>
     semDisplay[FormatEquationLaTeX[prob["Auxiliary"], auxTarget, z, "TargetSymbol" -> auxTeX, "Aliases" -> aliases]]];
  out = out <> "\\noindent\\textit{Ansatz.}\n" <>
    semDisplay[targetTeX <> "(" <> semSymbolTeX[z, aliases] <> ") = " <>
      semAtomTeX[prob["Relation"], auxHead, z, auxTeX, aliases] <> "."];
  If[TrueQ[Lookup[opts, "IncludeVerification", True]],
   out = out <> "\\noindent\\textit{Solver status:} " <> ToString[Lookup[result, "Status", "Unknown"]] <>
     " (domain: $" <> If[prob["Domain"] === Reals, "\\mathbb{R}", "\\mathbb{C}"] <> "$).\n"];
  fams = Lookup[opts, "Families", Lookup[result, "Families", {}]];
  If[fams === {},
   out = out <> "\\par\\noindent No solution families found within the declared ansatz.\n",
   out = out <> "\\subsection*{Exact solution families}\n";
   Do[
    f = fams[[i]];
    form = Lookup[f, "Formula", Indeterminate];
    cond = Lookup[f, "Conditions", True];
    domC = Lookup[f, "DomainCondition", True];
    realC = Lookup[f, "RealityCondition", True];
    status = Lookup[f, "Status", "Unverified"];
    out = out <> "\\par\\noindent\\textbf{Family " <> ToString[i] <> "} (" <>
      ToString[Lookup[f, "AuxiliaryMethod", Lookup[f, "Source", "SEM"]]] <>
      If[TrueQ[Lookup[opts, "IncludeVerification", True]], ", " <> ToString[status], ""] <> ").\n";
    out = out <> semDisplay[targetTeX <> "(" <> semSymbolTeX[z, aliases] <> ") = " <>
      semAtomTeX[Together[form], uHead, z, targetTeX, aliases]];
    out = out <> "\\noindent\\textit{Conditions:} $" <>
      FormatConditionLaTeX[cond, "Aliases" -> aliases] <> "$";
    If[domC =!= True, out = out <> "; \\textit{domain:} $" <> FormatConditionLaTeX[domC, "Aliases" -> aliases] <> "$"];
    If[realC =!= True, out = out <> "; \\textit{reality:} $" <> FormatConditionLaTeX[realC, "Aliases" -> aliases] <> "$"];
    out = out <> ".\n",
    {i, Length[fams]}]];
  out
];

Options[ToLaTeXContent] = {
  "SourceOnly" -> False,
  "Style" -> "Kudryashov",
  "Language" -> "en",
  "IncludeProvenanceTable" -> False,
  "SourceGroups" -> None,
  "ODEID" -> None,
  "Aliases" -> <||>,
  "Metadata" -> <||>,
  "TargetSymbol" -> Automatic,
  "AuxiliarySymbol" -> Automatic,
  "IncludeRealRegimes" -> True,
  "IncludeDegenerateLimits" -> True,
  "IncludeConstants" -> True,
  "IncludeVerification" -> True,
  "IncludeNotation" -> False,
  "Canonical" -> True
};

ToLaTeXContent[input_Association, OptionsPattern[]] := Module[
  {aliases = OptionValue["Aliases"], opts, u, z, uHead, targetTeX, out = "", eq, pres, names, rules, aMap,
   lbl = semTextLabels[OptionValue["Language"]], groups = OptionValue["SourceGroups"], odeId = OptionValue["ODEID"], tName},
  opts = <|
    "Style" -> OptionValue["Style"],
    "Language" -> OptionValue["Language"],
    "Aliases" -> aliases,
    "Metadata" -> OptionValue["Metadata"],
    "IncludeRealRegimes" -> OptionValue["IncludeRealRegimes"],
    "IncludeDegenerateLimits" -> OptionValue["IncludeDegenerateLimits"],
    "IncludeConstants" -> OptionValue["IncludeConstants"],
    "IncludeVerification" -> OptionValue["IncludeVerification"]|>;
  Which[
    (* Case A: ProfileUnion association (compute ProfilePresentation automatically) *)
    KeyExistsQ[input, "Charts"] && KeyExistsQ[input, "Coordinates"] && KeyExistsQ[input, "Original"],
      pres = ProfilePresentation[input,"ODECoordinates"->If[KeyExistsQ[input,"SourceDegree"],"Both",False]];
      names = Join[Table["A_{"<>ToString[j]<>"}",{j,0,input["AmplitudeCount"]-1}],
        {"p_0","p_2","p_1","p_0","p_1","p_0","L","q","v","C"}];
      aMap=Join[aliases,AssociationThread[Join[input["Coordinates"],input["States"],{input["Value"]}],names]];
      opts["Aliases"] = aMap;
      u = input["Target"]; z = input["Variable"]; uHead = Head[u];
      targetTeX = If[OptionValue["TargetSymbol"] === Automatic, semSymbolTeX[uHead, aMap], OptionValue["TargetSymbol"]];
      opts["TargetSymbol"] = targetTeX;
      If[KeyExistsQ[OptionValue["Metadata"], "Title"],
       out = out <> "\\section*{" <> OptionValue["Metadata"]["Title"] <> "}\n"];
      If[TrueQ[OptionValue["IncludeNotation"]],
       out = out <> lbl["Notation"] <> "\\par\n"];
      If[!TrueQ[OptionValue["SourceOnly"]],out = out <> semDisplay[FormatEquationLaTeX[input["Original"], u, z, "TargetSymbol" -> targetTeX, "Aliases" -> aMap, "ClearDenominator" -> True]]];
      If[TrueQ[OptionValue["IncludeProvenanceTable"]] && AssociationQ[groups] && odeId =!= None && Length[pres["Charts"]] >= 2,
       out = out <> semFormatProvenanceTable[groups, odeId, pres["Charts"][[2]]["Type"], lbl]];
      Do[
       tName = Lookup[lbl["FamilyTitle"], pres["Charts"][[i]]["Type"], pres["Charts"][[i]]["Type"] <> " " <> lbl["FamilyWord"]];
       out = out <> "\\subsection*{" <> If[ToLowerCase[OptionValue["Language"]]==="ru","Решение ","Solution "]<>ToString[i] <> "}\n" <>
         Module[{kind=pres["Charts"][[i]]["Type"],local=aMap,lead="",inv=input["FlowInvariants"],bs,projected},
          If[Lookup[input,"SourceDegree",0]===4,
           Switch[kind,
            "Riccati",local=Append[local,inv[[1]]->"K"];
             lead=semDisplay["p_1=0,\\qquad p_0=p_2^2/4,\\qquad K=-p_2/2,\\qquad q'=K-q^2"],
            "Cubic",local=Join[local,<|inv[[5]]->"g_2",inv[[6]]->"g_3"|>];
             lead=semDisplay["p_1=0,\\qquad W=q^2+p_2/3"]<>
              semSystem[{"g_2=4p_2^2/3-4p_0","g_3=4p_2p_0/3-8p_2^3/27"}]]];
          If[kind==="Bernoulli",local=Append[local,inv[[1]]->"p_1"]];
          bs=Lookup[pres["Charts"][[i]],"ODEBranches",{}];
          If[bs=!={} && AllTrue[bs,#["Unresolved"]==={} &] &&
             AllTrue[bs,Intersection[constantSymbols[#["Profile"]],input["Coordinates"]]==={}&],
            projected=semProjectedTeX[#,input,local,opts]& /@ bs;
            If[Max[StringLength/@Flatten[StringSplit[#,"\n"]& /@ projected]]>380,
              lead<>semFormatProfileChart[pres["Charts"][[i]],input,local,opts],
              StringRiffle[projected,If[opts["Language"]==="ru","\\centerline{или}","\\centerline{or}"]]],
          lead<>semFormatProfileChart[pres["Charts"][[i]], input, local, opts]]],
       {i, Length[pres["Charts"]]}];
      If[TrueQ[OptionValue["IncludeConstants"]],
       eq = input["Equilibrium"];
       out = out <> "\\par\\medskip\\noindent\\textit{" <> lbl["ConstHead"] <> "} " <>
         semFormatConstants[eq, input["Value"], targetTeX, aMap, lbl]];
      out,

    (* Case B: SolveProblem result association *)
    KeyExistsQ[input, "Problem"] && KeyExistsQ[input, "Families"],
      If[OptionValue["TargetSymbol"] =!= Automatic, opts["TargetSymbol"] = OptionValue["TargetSymbol"]];
      If[OptionValue["AuxiliarySymbol"] =!= Automatic, opts["AuxiliarySymbol"] = OptionValue["AuxiliarySymbol"]];
      If[TrueQ[OptionValue["Canonical"]],
       opts["Families"] = SolutionFamilies[input, "Canonical" -> True]];
      semFormatSolveResult[input, opts],

    True,
      Failure["UnsupportedLaTeXInput", <|"Keys" -> Keys[input]|>]
  ]
];

Options[ToLaTeXWrapper] = {
  "Title" -> "Simplest Equation Method Report",
  "Author" -> "",
  "Date" -> "",
  "Language" -> "en",
  "DocumentClass" -> "article",
  "ClassOptions" -> {"10pt", "a4paper"},
  "Margin" -> "15mm",
  "Inline" -> True,
  "ContentPath" -> "solutions-content.tex"
};

ToLaTeXWrapper[content_String, OptionsPattern[]] := Module[
  {clsOpts = StringRiffle[OptionValue["ClassOptions"], ","],
   title = OptionValue["Title"], author = OptionValue["Author"], date = OptionValue["Date"],
   lang = ToLowerCase[OptionValue["Language"]], preamble, body},
  preamble = "\\documentclass[" <> clsOpts <> "]{" <> OptionValue["DocumentClass"] <> "}\n" <>
    "\\usepackage[margin=" <> OptionValue["Margin"] <> "]{geometry}\n" <>
    "\\usepackage{amsmath,amssymb,xcolor}\n" <>
    "\\providecommand{\\SEMsolution}[1]{\\colorbox[rgb]{1,0.963,0.79}{$\\displaystyle #1$}}\n" <>
    If[lang === "ru", "\\usepackage{fontspec}\n\\setmainfont{Times New Roman}\n", ""] <>
    "\\setlength{\\parindent}{0pt}\n" <>
    "\\setlength{\\abovedisplayshortskip}{1pt}\n" <>
    "\\setlength{\\belowdisplayshortskip}{2pt}\n" <>
    "\\setlength{\\abovedisplayskip}{3pt}\n" <>
    "\\setlength{\\belowdisplayskip}{3pt}\n" <>
    If[title =!= "", "\\title{" <> title <> "}\n", ""] <>
    If[author =!= "", "\\author{" <> author <> "}\n", ""] <>
    If[date =!= "", "\\date{" <> date <> "}\n", "\\date{}\n"] <>
    "\\begin{document}\n" <>
    If[title =!= "", "\\maketitle\n", ""] <>
    "\\renewcommand{\\subsection}[2]{\\par\\medskip{\\large\\bfseries #2}\\par}\n";
  body = If[TrueQ[OptionValue["Inline"]],
    content,
    "\\input{" <> OptionValue["ContentPath"] <> "}\n"];
  preamble <> body <> "\\end{document}\n"
];

Options[ExportLaTeX] = Join[
  Options[ToLaTeXContent],
  {"Mode" -> "Standalone", "Title" -> "Simplest Equation Method Report",
   "Author" -> "", "Date" -> "", "Margin" -> "15mm", "ContentPath" -> None,
   "CompilePDF" -> False}
];

ExportLaTeX[input_, outputPath_String, opts : OptionsPattern[]] := Module[
  {mode = OptionValue["Mode"], content, text, dir, cPath, cOpts, wOpts, texBin, cmdRes},
  cOpts = FilterRules[{opts}, Options[ToLaTeXContent]];
  content = If[StringQ[input], input, ToLaTeXContent[input, Sequence @@ cOpts]];
  If[FailureQ[content], Return[content]];
  dir = DirectoryName[outputPath];
  If[dir =!= "" && !DirectoryQ[dir], CreateDirectory[dir, CreateIntermediateDirectories -> True]];
  text = Switch[mode,
    "Content", content,
    "Wrapper",
      cPath = If[OptionValue["ContentPath"] === None, "solutions-content.tex", OptionValue["ContentPath"]];
      ToLaTeXWrapper["", "Inline" -> False, "ContentPath" -> cPath, "Language" -> OptionValue["Language"],
        "Title" -> OptionValue["Title"], "Author" -> OptionValue["Author"],
        "Date" -> OptionValue["Date"], "Margin" -> OptionValue["Margin"]],
    "Standalone",
      ToLaTeXWrapper[content, "Inline" -> True, "Language" -> OptionValue["Language"],
        "Title" -> OptionValue["Title"], "Author" -> OptionValue["Author"],
        "Date" -> OptionValue["Date"], "Margin" -> OptionValue["Margin"]],
    _, Return[Failure["InvalidLaTeXMode", <|"Mode" -> mode|>]]];
  Export[outputPath, text, "Text", CharacterEncoding -> "UTF-8"];
  If[TrueQ[OptionValue["CompilePDF"]] && mode === "Standalone",
   texBin = SelectFirst[{
     FileNameJoin[{DirectoryName[$InputFileName, 3], "tmp", "tectonic", "tectonic.exe"}],
     "tectonic", "pdflatex"}, FileExistsQ[#] || # === "tectonic" || # === "pdflatex" &, None];
   If[texBin =!= None,
    cmdRes = RunProcess[{texBin, outputPath}, ProcessDirectory -> If[dir === "", Directory[], dir]];
    Return[<|"Output" -> outputPath, "Mode" -> mode, "PDFExitCode" -> cmdRes["ExitCode"]|>]]];
  <|"Output" -> outputPath, "Mode" -> mode, "Bytes" -> ByteCount[text]|>
];
