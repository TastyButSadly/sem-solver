(* Standalone CLI for modular LaTeX export (content / wrapper / standalone + optional PDF).
   Usage:
     wolframscript -file scripts/export-latex.wls --input <file.wxf|kudryashov-2026> \
       --mode content|wrapper|standalone --output <out.tex> \
       [--content-file <frag.tex>] [--title "..."] [--no-real-regimes] [--no-limits] [--compile]
*)

$CharacterEncoding = "UTF-8";
scriptDir = DirectoryName[$InputFileName];
repoRoot = DirectoryName[scriptDir];
Get[FileNameJoin[{repoRoot, "SimplestEquation", "Kernel", "SimplestEquation.wl"}]];

parseArgs[raw_List] := Module[{map = <||>, i = 1, key, val},
  While[i <= Length[raw],
    key = raw[[i]];
    If[StringStartsQ[key, "--"],
      If[i < Length[raw] && !StringStartsQ[raw[[i + 1]], "--"],
        map[StringDrop[key, 2]] = raw[[i + 1]]; i += 2,
        map[StringDrop[key, 2]] = True; i++],
      i++]];
  map
];

rawCliArgs = If[ListQ[$ScriptCommandLine] && Length[$ScriptCommandLine] >= 2,
  Rest[$ScriptCommandLine],
  Module[{pos = FirstPosition[$CommandLine, _?(StringQ[#] && StringEndsQ[#, "export-latex.wls"] &), Missing[], {1}, Heads -> False]},
    If[MissingQ[pos], {}, Drop[$CommandLine, First[pos]]]]];
opts = parseArgs[rawCliArgs];
If[!KeyExistsQ[opts, "input"] && Length[rawCliArgs] >= 3,
  opts["input"] = rawCliArgs[[1]];
  opts["mode"] = rawCliArgs[[2]];
  opts["output"] = rawCliArgs[[3]];
  If[Length[rawCliArgs] >= 4, opts["content-file"] = rawCliArgs[[4]]];
  If[Length[rawCliArgs] >= 5, opts["title"] = rawCliArgs[[5]]];
  If[Length[rawCliArgs] >= 6, opts["lang"] = rawCliArgs[[6]]]];

inputSpec = Lookup[opts, "input", None];
outputPath = Lookup[opts, "output", None];
mode = Switch[ToLowerCase[ToString[Lookup[opts, "mode", "standalone"]]],
  "content", "Content",
  "wrapper", "Wrapper",
  "standalone", "Standalone",
  _, Print["Invalid --mode. Use content, wrapper, or standalone."]; Exit[2]];

If[!StringQ[inputSpec] || !StringQ[outputPath],
  Print["Usage: wolframscript -file scripts/export-latex.wls <kudryashov-2026|file.wxf> <content|wrapper|standalone> <out.tex> [content-file] [title] [en|ru]"];
  Exit[2]];

lang = ToLowerCase[ToString[Lookup[opts, "lang", "ru"]]];
title = Lookup[opts, "title", Automatic];
If[title === Automatic || title === "" || !StringQ[title],
  title = SimplestEquation`Private`semTextLabels[lang]["ReportTitle"]];
contentPath = Lookup[opts, "content-file", None];
realRegimes = !KeyExistsQ[opts, "no-real-regimes"];
degLimits = !KeyExistsQ[opts, "no-limits"];
compilePDF = TrueQ[Lookup[opts, "compile", False]];

(* Build content from either a Kudryashov benchmark batch (including groups.json provenance table!) or a WXF checkpoint. *)
contentOrResult = Which[
  inputSpec === "kudryashov-2026" && !KeyExistsQ[opts,"merged"],
    Module[{eqs,inputs,prepare},
     Get[FileNameJoin[{repoRoot,"benchmarks","kudryashov-2026","Cases.wl"}]];
     eqs=KudryashovSEMBenchmark`EquationGroups[];
     inputs=Select[KudryashovSEMBenchmark`BenchmarkCases[],#["Control"]===None&];
     prepare[item_]:=Module[{id=item["ODE"],p=item["Problem"],eq,uv,heading=""},
       eq=eqs[[id]];
       If[eq["Original"]=!=eq["Residual"],
        uv=First[Cases[eq["Original"],f_Symbol[x_Symbol,t_Symbol]/;SymbolName[f]==="u":>f[x,t],Infinity]];
        heading=SimplestEquation`Private`semDisplay[SimplestEquation`FormatEquationLaTeX[eq["Original"],uv,First[uv],"PDEVariables"->List@@uv]]<>
        "$u(x,t)=y(x-C_0t)$. "<>If[TrueQ[eq["Integrated"]],If[lang==="ru",FromCharacterCode[{1055,1086,1089,1083,1077,32,1080,1085,1090,1077,1075,1088,1080,1088,1086,1074,1072,1085,1080,1103}],"After one integration"],""]];
       Join[p,<|"Chapter"->id,"SourceNumber"->item["AuxiliaryNumber"],"HeadingTeX"->heading|>]];
     SimplestEquation`ToLaTeXContent[prepare/@SortBy[inputs,{#["ODE"],#["AuxiliaryNumber"]}&],"Language"->lang,
      "IncludeRealRegimes"->realRegimes,"IncludeDegenerateLimits"->degLimits]],
  inputSpec === "kudryashov-2026",
    Module[{benchDir = FileNameJoin[{repoRoot, "benchmarks", "kudryashov-2026"}], cases, groups, buf = "", i, grp, ps, ids, uRes, meta, frag,
      groupsPath, groupsData = None, eqWord, andWord},
      Get[FileNameJoin[{benchDir, "Cases.wl"}]];
      groupsPath = FileNameJoin[{benchDir, "groups.json"}];
      If[FileExistsQ[groupsPath], groupsData = Import[groupsPath, "RawJSON"]];
      lbl = SimplestEquation`Private`semTextLabels[lang];
      eqWord = {lbl["EqSingular"] <> " ", lbl["EqPlural"] <> " "};
      andWord = lbl["AndWord"];
      cases = Select[KudryashovSEMBenchmark`BenchmarkCases[], #["Control"] === None &];
      groups = GatherBy[cases, #["Problem"]["Original"] &];
      Do[
        grp = groups[[i]];
        ps = Lookup[grp, "Problem"];
        ids = DeleteDuplicates[Lookup[grp, "ODE"]];
        uRes = SimplestEquation`ProfileUnion[ps];
        If[!AssociationQ[uRes], Print["ProfileUnion failed for ", ids]; Exit[1]];
        meta = <|"Title" -> If[Length[ids] > 1, eqWord[[2]], eqWord[[1]]] <> StringRiffle[ToString /@ ids, andWord]|>;
        If[i > 1, buf = buf <> "\\clearpage\n"];
        frag = SimplestEquation`ToLaTeXContent[uRes,
          "Metadata" -> meta, "Language" -> lang,
          "IncludeProvenanceTable" -> KeyExistsQ[opts, "with-table"],
          "SourceGroups" -> groupsData, "ODEID" -> Last[ids],
          "IncludeNotation" -> (i === 1),
          "IncludeRealRegimes" -> realRegimes, "IncludeDegenerateLimits" -> degLimits];
        buf = buf <> frag,
        {i, Length[groups]}];
      buf],
  FileExistsQ[inputSpec] && StringEndsQ[ToLowerCase[inputSpec], ".wxf"],
    SimplestEquation`LoadComputation[inputSpec],
  True,
    Print["Unsupported or missing --input: ", inputSpec]; Exit[2]
];

res = SimplestEquation`ExportLaTeX[contentOrResult, outputPath,
  "Mode" -> mode, "Language" -> lang, "Title" -> title, "ContentPath" -> contentPath,
  "IncludeRealRegimes" -> realRegimes, "IncludeDegenerateLimits" -> degLimits,
  "CompilePDF" -> compilePDF];
If[FailureQ[res], Print["ExportLaTeX failed: ", res]; Exit[1]];
Print["Exported ", mode, " LaTeX -> ", outputPath, If[KeyExistsQ[res, "PDFExitCode"], " (PDF exit " <> ToString[res["PDFExitCode"]] <> ")", ""]];
Exit[If[Lookup[res, "PDFExitCode", 0] === 0, 0, 1]];
