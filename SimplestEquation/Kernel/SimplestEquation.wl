BeginPackage["SimplestEquation`"];
LogDerivativeReduction::usage = "LogDerivativeReduction[equation, u[z], z, q[z]] finds guarded linear auxiliary equations for u = q'/q by matching a differential identity.";
ProfilePresentation::usage = "ProfilePresentation[union] produces compact profiles, equivalent coefficient definitions, conditions and alternative cases under the original guards. Set \"ODECoordinates\" -> True for branch maps over ODE parameters, or \"Both\" for both representations.";
FormatEquationLaTeX::usage = "FormatEquationLaTeX[expr, target, var, options] formats an ODE/PDE residual in canonical descending N. A. Kudryashov notation.";
FormatConditionLaTeX::usage = "FormatConditionLaTeX[cond, options] formats algebraic parameter restrictions and non-degeneracy guards as clean LaTeX.";
ToLaTeXContent::usage = "ToLaTeXContent[resultOrUnion, options] emits a pure embeddable LaTeX body fragment (no document preamble) for \\input{...} inclusion.";
ToLaTeXWrapper::usage = "ToLaTeXWrapper[content, options] emits a standalone compilable LaTeX document wrapper around a content fragment or \\input{...} path.";
ExportLaTeX::usage = "ExportLaTeX[resultOrUnion, path, options] exports LaTeX in Mode -> \"Content\", \"Wrapper\", or \"Standalone\" (with optional CompilePDF -> True).";
ProfileSourceGroups::usage = "ProfileSourceGroups[sources] groups verified variant indices by source and destination, preserving joint alternatives.";
ProfileUnion::usage = "ProfileUnion[problems] returns normalized implicit polynomial conditions for a union of free polynomial auxiliary inputs over the complex numbers." ;
GaugeNormalizeProblem::usage = "GaugeNormalizeProblem[problem] applies an exact invertible affine or scaling gauge reduction to a free-coefficient autonomous auxiliary ODE (e.g., Riccati -> Q'=K-Q^2, Cubic -> (Q')^2=4Q^3-g2 Q-g3, Quartic -> (Q')^2=Q^4+r Q^2+s Q+t) while recording the exact LiftRules.";
CreateProblem::usage = "CreateProblem[original,auxiliary,representation] captures three literal Associations before evaluation. Supports autonomous rational differential expressions, explicit scalar auxiliary ODEs, squared-slope equations and explicit z-dependent coefficients with Autonomy -> \"ExplicitVariable\". Original denominator restrictions are retained.";
CompileProblem::usage = "CompileProblem[problem] builds polynomial flow charts and a substituted residual by total differentiation. Squared-slope equations use a regular flow chart and a separate equilibrium chart.";
IdentityConditions::usage = "IdentityConditions[chart,options] collects coefficient equations and computes their Reduce condition. Constant auxiliary roots are checked separately.";
CompileConditions::usage = "CompileConditions[chart] compiles rational substitution, component equations, denominator restrictions and a nonconstant auxiliary seed into exact algebraic conditions, without solving them.";
SearchIdentities::usage = "SearchIdentities[problem,options] searches coefficient identities on every chart, then optionally reconstructs and verifies explicit formulas. Sufficient families do not establish completeness.";
VerifySolution::usage = "VerifySolution[problem,auxiliaryFormula,conditions] checks the original auxiliary equation and original ODE by fresh substitution. Conditions must describe parameters, not isolated independent-variable values.";
SolveProblem::usage = "SolveProblem[problem,options] applies classical SEM: substitute, reduce derivatives, equate coefficients, Reduce, solve the original auxiliary equation and verify formulas. CoefficientStrategy accepts \"AlgebraicFirst\" (default), \"Direct\" or \"GroebnerBasis\". No invariant-ideal closure is run.";
SolutionFamilies::usage = "SolutionFamilies[result] presents the verified families in the original dependent variable where an exact change of representation is available. \"Canonical\" -> False disables the equilibrium and affine-force projections and returns the classical reconstruction records, with formulas left in terms of the auxiliary function. The original reconstruction records stay in result[\"Families\"].";
SemSteps::usage = "SemSteps[problem,options] returns the five readable stages: substituted relation and jets, residual, coefficient system, conditional coefficient solution and reconstruction with checks.";
PrintSemSteps::usage = "PrintSemSteps[result] prints the five stages of a SolveProblem or SemSteps result in InputForm.";
CertifyFamily::usage = "CertifyFamily[problem,family] reruns nonempty-local-domain certification for a family produced with DomainCertification -> Basic and returns the updated family.";
PlannedProblem::usage = "PlannedProblem[orig,aux,row] turns a guarded AnsatzPlan row into a problem.";
BatchFamilies::usage = "BatchFamilies[result] retains joint parameter and verification conditions of raw solver families.";
ScanSolutions::usage = "ScanSolutions[orig,auxiliaries] runs planned bases and returns Runs, the guarded Union, and CompactUnion with normalized formula charts.";
PoleStrata::usage = "PoleStrata[residual,u[z],z] gives candidate integral pole orders and dominant-face guards over the complex numbers.";
AnsatzPlan::usage = "AnsatzPlan[original,auxiliary] proposes guarded polynomial and rational bases for autonomous polynomial flows.";
PoleBalance::usage = "PoleBalance[residual,u[z],z] (or PoleBalance[equation,u[z],z]) returns generic dominant pole orders, the leading-amplitude equation and the amplitude-dependent resonance equation. Degenerate balances that force a zero amplitude are dropped. FuchsPolynomial and FuchsIndices give the resonance polynomial after eliminating the leading amplitude; this is still not a full Painleve compatibility test.";
LaurentAnsatz::usage = "LaurentAnsatz[generator, {minDegree, maxDegree}] builds a Laurent polynomial ansatz Sum[c_k generator^k] and records denominator guards when minDegree < 0.";
RationalAnsatz::usage = "RationalAnsatz[generator, {numDegree, denDegree}] builds a normalized rational ansatz P(generator)/(1 + Q(generator)) with its denominator guard.";
ReducePDE::usage = "ReducePDE[pde, u[x, t], y[z]] applies a traveling-wave reduction and automatically integrates exact total derivatives, returning an Association compatible with CreateProblem.";
AutoAnsatz::usage = "AutoAnsatz[originalAssoc, auxiliaryAssoc] uses PoleBalance to synthesize admissible polynomial, Riemann-Roch elliptic, and logarithmic ansatzes automatically.";
PolynomialAnsatz::usage = "PolynomialAnsatz[generators,maxDegree] returns a complete polynomial of total degree at most maxDegree, its coefficients and monomial basis. Accepts symbols as well as function/derivative expressions like w[z] and w'[z].";
PainleveTest::usage = "PainleveTest[problem] checks Laurent recursion at resonances for generic scalar autonomous polynomial ODE balances. Unsupported or undecided cases are reported explicitly.";
SaveComputation::usage = "SaveComputation[data,path] saves an exact trusted local WXF checkpoint, without overwriting an existing file.";
LoadComputation::usage = "LoadComputation[path] loads a trusted local checkpoint of the same implementation version. It is not an untrusted-code sandbox.";
Begin["`Private`"];
$checkpointFormatVersion = 1;
$semLimits = <|"Discrete" -> 1, "RealGroup" -> 10, "Equilibria" -> 2,
  "DeadlineMargin" -> 0.2, "Feasible" -> 1, "ResidualSimplify" -> 3, "IdentitySimplify" -> 0.5,
  "ResidualReduce" -> 2, "DomainSimplify" -> 1, "RealitySimplify" -> 1,
  "CheapDomain" -> 0.1, "Certificate" -> 0.3, "LocalDomainSimplify" -> 0.25,
  "IntervalResolve" -> 1, "PointCheck" -> 0.05|>;
loadFailed = False;
With[{root = DirectoryName[$InputFileName], modules = {"Model.wl", "Differential.wl", "PDE.wl", "SearchPlan.wl", "Reading.wl", "FirstIntegral.wl", "LogDerivative.wl", "NormalForm.wl", "SolutionNormalForm.wl", "PlotSample.wl", "Batch.wl", "Gauge.wl", "Reconstruct.wl", "Solutions.wl", "Algebra.wl", "Classical.wl", "Profiles.wl", "Union.wl", "ODEProjection.wl", "ProfilePresentation.wl", "Presentation.wl", "LaTeX.wl", "SourceReport.wl", "Storage.wl"}},
 With[{missing = Select[modules, !FileExistsQ[FileNameJoin[{root, #}]] &]},
  If[missing === {},
   Scan[Function[file, If[Get[FileNameJoin[{root, file}]] === $Failed, loadFailed = True]], modules],
   Message[Get::noopen, FileNameJoin[{root, First[missing]}]];
   loadFailed = True
  ]
 ]
];
End[];
EndPackage[];
If[SimplestEquation`Private`loadFailed,
 Unprotect[$Packages];
 $Packages = DeleteCases[$Packages, "SimplestEquation`"];
 Protect[$Packages];
 $Failed,
 Null]
