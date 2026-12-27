"use strict";
const $=id=>document.getElementById(id);
const config=JSON.parse($("config").textContent);
const icons={history:"M3 12a9 9 0 1 1 3 6.7M3 5v7h7m2-5v5l3 2",help:"M12 22a10 10 0 1 0 0-20 10 10 0 1 0 0 20M9 9a3 3 0 1 1 4 3q-1 .4-1 2M12 17v.1",
 book:"M12 6Q7 3 2 5v14q5-2 10 1 5-3 10-1V5q-5-2-10 1v14",down:"m6 9 6 6 6-6",arrow:"M4 12h16m-7-7 7 7-7 7",
 tune:"M3 7h3m5 0h10M3 17h10m5 0h3M11 7a2.5 2.5 0 1 0-5 0 2.5 2.5 0 1 0 5 0M18 17a2.5 2.5 0 1 0-5 0 2.5 2.5 0 1 0 5 0",
 export:"M12 3v12m-5-5 5 5 5-5M4 15v5h16v-5",check:"M12 22a10 10 0 1 0 0-20 10 10 0 0 0 0 20m-5-10 3 3 7-7",copy:"M9 9h12v12H9zM15 5V3H3v12h2"};
const icon=k=>'<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="'+icons[k]+'"/></svg>';
document.querySelectorAll("[data-icon]").forEach(i=>i.innerHTML=icon(i.dataset.icon));
const esc=x=>String(x??"").replaceAll("&","&amp;").replaceAll("<","&lt;").replaceAll(">","&gt;").replaceAll('"',"&quot;");
function tex(x){
 return String(x||"").replaceAll("SimplestEquation$\\grave{ }$Private$\\grave{ }$","").replaceAll("SEMUser$\\grave{ }$","")
 .replace(/\\text\{(sem[A-Z][A-Za-z0-9]*|[A-Za-z][0-9]+)\}/g,"$1").replace(/\bsem([AC])_?/g,"$1_").replaceAll("semRate","\\lambda");
}
function math(value,displayMode=true){
 let t=tex(value);
 try{return '<div class="math">'+katex.renderToString(t,{displayMode,output:"htmlAndMathml",throwOnError:true,trust:false,maxExpand:12000})+'</div>'}
 catch{return '<div class="math"><code>'+esc(value)+'</code></div>'}
}
// KaTeX renders MathML and a visual tree. Copy each selected expression once.
document.addEventListener("copy",event=>{
 const selection=window.getSelection();
 if(!event.clipboardData||!selection||selection.isCollapsed||!selection.rangeCount)return;
 if(event.target.matches?.("textarea,input"))return;
 const range=selection.getRangeAt(0).cloneRange();
 const mathAt=node=>(node.nodeType===1?node:node.parentElement)?.closest(".katex");
 const start=mathAt(range.startContainer),end=mathAt(range.endContainer);
 if(start)range.setStartBefore(start);
 if(end)range.setEndAfter(end);
 const fragment=range.cloneContents();
 if(!fragment.querySelector(".katex"))return;
 for(const formula of fragment.querySelectorAll(".katex")){
   const source=formula.querySelector('annotation[encoding="application/x-tex"]');
   if(source)formula.replaceWith(document.createTextNode("\\("+source.textContent+"\\)"))
 }
 fragment.querySelectorAll("button,svg,details:not([open]),[hidden]").forEach(el=>el.remove());
 fragment.querySelectorAll("div,p,h2,h3,summary,br").forEach(el=>el.append("\n"));
 const text=fragment.textContent.replace(/\n{3,}/g,"\n\n").trim();
 if(text){
   event.preventDefault();
   event.clipboardData.setData("text/plain",text)
 }
});
const condition=(label,value)=>'<div class="condition"><span>'+label+'</span>'+math(value)+'</div>';
const actions=[];
function copyButton(value){
 return '<button class="plain copy" data-copy="'+(actions.push(value)-1)+
   '" aria-label="Copy LaTeX" title="Copy LaTeX">'+icon("copy")+'</button>'
}
function banner(text,error=false){
 $("status").hidden=!text;$("status").className=error?"error":"busy";$("status").textContent=text;
}
async function copy(value){
 try{await navigator.clipboard.writeText(value);$("toast").hidden=false;$("toast").textContent="Copied";setTimeout(()=>$("toast").hidden=true,1800)}
 catch{window.prompt("Copy the text",value)}
}
const flowNames={log_derivative:"Logarithmic derivative",riccati:"Riccati",cubic:"Cubic",quartic:"Quartic",bernoulli:"Bernoulli",linear:"Linear"};
const flowTex={
 riccati:"q'=K-q^2", cubic:"(q')^2=4q^3-g_2 q-g_3",
 quartic:"(q')^2=q^4+r q^2+s q+t", bernoulli:"q'=a_1 q+a_2 q^3",
 linear:"q'=\\lambda q"
};
const defaults=config.defaults;
const normalizedPresets={riccati_full:"riccati",cubic_full:"cubic",quartic_full:"quartic"};
$("presets").innerHTML=Object.entries(flowNames).filter(([v])=>Object.hasOwn(flowTex,v)).map(([v,n])=>
 '<label class="check"><input type="checkbox" value="'+v+'" '+(defaults.includes(v)?"checked":"")+'><span>'+n+'</span>'+math(flowTex[v])+'</label>'
).join("");
const examples=[
 {name:"Nonlinear oscillator", equation:"u''-\\beta u^3+\\alpha u=0",flow:"riccati", relation:"u=A_0+A_1q"},
 {name:"Korteweg–de Vries equation",equation:"u_t+a u u_x+c u_{xxx}=0",
   flow:"riccati",is_pde:true,target:"u[x,t]",assumptions:"a != 0 && c != 0",relation:"y=A_0+A_1q+A_2q^2"},
 {name:"Third-order nonlinear ODE with a source term",
   equation:"beta*Derivative[3][y][z]+3*beta*y[z]^2*Derivative[1][y][z]+3*beta*Derivative[1][y][z]^2+3*beta*y[z]*Derivative[2][y][z]-mu*Derivative[2][y][z]-c0*Derivative[1][y][z]+alpha*y[z]+delta*y[z]^2+2*mu*y[z]^3==0",
   latex:"\\beta y'''+3\\beta y^2y'+3\\beta(y')^2+3\\beta y y''-\\mu y''-c_0 y'+\\alpha y+\\delta y^2+2\\mu y^3=0",
   flow:"riccati",target:"y[z]",reduction:true,relation:"y=q'/q",source:"https://www.mdpi.com/2227-7390/14/13/2431"},
 {name:"Korteweg–de Vries–Burgers equation with a source term",
   equation:"Derivative[0,1][u][x,t]+6*u[x,t]*Derivative[1,0][u][x,t]+Derivative[3,0][u][x,t]==mu*Derivative[2,0][u][x,t]+alpha*u[x,t]+beta*u[x,t]^2",
   latex:"u_t+6uu_x+u_{xxx}=\\mu u_{xx}+\\alpha u+\\beta u^2",flow:"riccati",flows:["riccati","cubic"],
   is_pde:true,target:"u[x,t]",relation:"y=A_0+A_1q+A_2q^2",
   source:"https://www.sciencedirect.com/science/article/pii/S0960077925013931"},
 {id:"linear",name:"Linear equation",equation:"u'-a u=0",flow:"linear",relation:"u=A_1q"}
];
const exampleButton=(e,i)=>'<button type="button" class="plain accent" data-example="'+i+'">'+esc(e.name)+'</button>';
$("library").innerHTML=examples.map((e,i)=>'<section class="example">'+exampleButton(e,i)+
 '<dl><dt>Original equation</dt><dd>'+math(e.latex||e.equation)+'</dd><dt>Simplest equation</dt><dd>'+
 (e.reduction?'The linear equation is detected automatically':(e.flows||[e.flow]).map(flow=>math(flowTex[flow])).join(""))+'</dd><dt>Example ansatz</dt><dd>' +math(e.relation)+'</dd></dl>'+
 (e.source?'<a class="example-source" href="'+esc(e.source)+'" target="_blank" rel="noopener">Paper</a>':"")+'</section>' ).join("");
$("starters").innerHTML=examples.map(exampleButton).join("");
const lines=id=>$(id).value.split("\n").map(v=>v.trim()).filter(Boolean);
function readFlows(){
 return Array.from(document.querySelectorAll("#presets :checked"),x=>x.value).concat(lines("flows"));
}
function readPrefs(){
 return {is_pde:$("type").value==="pde",input_format:$("syntax").value,target:$("target").value.trim(),variable:$("variable").value.trim(),domain:"complexes",assumptions:$("assume").value.trim()||"True",time_limit:Number($("budget").value),include_logs:$("logs").checked,detect_log_derivative:$("detectLog").checked,auxiliaries:readFlows(),
 relations:$("ansatz").value==="manual"?lines("relations").map(r=>r.split("|").map(x=>x.trim())):"auto"}
}
let prefs=readPrefs(), response, saved="", running=false;
$("type").onchange=()=>{
 prefs.is_pde=$("type").value==="pde";
 if(prefs.target){
   const name=prefs.target.split("[")[0];
   prefs.target=name+(prefs.is_pde?"[x,t]":"["+prefs.variable+"]");
 }
 renderPrefs();
};
function refresh(){
 $("manual").hidden=$("ansatz").value!=="manual";
}
$("ansatz").onchange=refresh;
$("addFlow").onclick=()=>{$("customFlow").hidden=false;$("addFlow").hidden=true;$("flows").focus()};
function showCustomFlow(){
 $("customFlow").hidden=!$("flows").value;
 $("addFlow").hidden=!$("customFlow").hidden;
}
function renderPrefs(){
 const f=prefs.auxiliaries;
 $("type").value=prefs.is_pde?"pde":"ode";
 $("wave").hidden=!prefs.is_pde;
 $("variableLabel").textContent=prefs.is_pde?"Wave coordinate":"ODE variable";
 $("target").placeholder=prefs.is_pde?"u[x,t]":"Automatic";
 if(prefs.is_pde){
   const variable=prefs.variable;
   const name=(prefs.target||"u[x,t]").split("[")[0];
   $("wave").innerHTML=math(name+"(x,t)=y("+variable+"),\\quad "+variable+"=x-c_0t",false);
 }
 $("solve").firstChild.textContent=prefs.is_pde?"Find traveling waves":"Solve";
 $("syntax").value=prefs.input_format;$("assume").value=prefs.assumptions==="True"?"":prefs.assumptions;
 $("budget").value=prefs.time_limit;$("logs").checked=prefs.include_logs;$("detectLog").checked=prefs.detect_log_derivative;$("variable").value=prefs.variable;$("target").value=prefs.target;
 document.querySelectorAll("#presets input").forEach(i=>i.checked=f.includes(i.value));
 $("flows").value=f.filter(x=>!Object.hasOwn(flowNames,x)).join("\n");
 $("ansatz").value=prefs.relations==="auto"?"auto":"manual";
 $("relations").value=prefs.relations==="auto"?"":prefs.relations.map(pair=>pair.join(" | ")).join("\n");
 showCustomFlow();refresh();preview()
}
$("flowPreferences").onsubmit=e=>{
 e.preventDefault();
 const auxiliaries=readFlows();
 if(!auxiliaries.length)return alert("Select a simplest equation or enter your own.");
 prefs={...prefs,auxiliaries};
 $("simplestEquations").close();
 renderPrefs();
};
$("preferences").onsubmit=e=>{
 e.preventDefault();
 const p=readPrefs();
 if(p.relations!=="auto"&&(!p.relations.length||p.relations.some(x=>x.length!==2||!x[0]))){
   $("relations").focus();
   return alert("Enter the formula and coefficients separated by a vertical bar.");
 }
 prefs={...p,auxiliaries:prefs.auxiliaries};
 $("settings").close();
 renderPrefs();
};
$("resetFlows").onclick=()=>{$("flowPreferences").reset();showCustomFlow()};
$("resetPrefs").onclick=()=>{$("preferences").reset();refresh()};
function signature(){return JSON.stringify([$("eq").value,prefs])}
let previewTimer, previewKey, previewRevision=0;
let resizeEditor=()=>{};
if(!CSS.supports("field-sizing","content")){
 const equationInput=$("eq");
 let width=0;
 resizeEditor=()=>{
   equationInput.style.height="auto";
   equationInput.style.height=equationInput.scrollHeight+"px";
 };
 new ResizeObserver(([entry])=>{
   if(entry.contentRect.width===width)return;
   width=entry.contentRect.width;
   resizeEditor();
 }).observe(equationInput);
}
function preview(){
 resizeEditor();
 const equation=$("eq").value.trim(), format=prefs.input_format;
 const key=JSON.stringify([equation,format]);
 if(key!==previewKey){
   clearTimeout(previewTimer);
   previewKey=key;
   const revision=++previewRevision;
   const wolfram=format==="wolfram"||(format==="auto"&&
     (/\\\[[A-Za-z]+\]/.test(equation)||(!equation.includes("\\")&&/[\[\]]|==/.test(equation))));
   const box=$("preview");
   box.removeAttribute("aria-busy");
   if(!equation)box.innerHTML="<small>Equation preview</small>";
   else if(!wolfram)box.innerHTML=math(equation,false);
   else{
     box.innerHTML='<small role="status">Preparing preview…</small>';
     box.setAttribute("aria-busy","true");
     previewTimer=setTimeout(async()=>{
       let result;
       try{result=await post({tool:"preview",arguments:{equation}})}
       catch{result=null}
       if(previewRevision!==revision)return;
       box.removeAttribute("aria-busy");
       box.innerHTML=result?.ok?math(result.latex,false):
         result?'<small>Check the equation syntax</small>':'<small>Preview unavailable</small>';
     },260)
   }
 }
 updateResultState();
}
function updateResultState(){
 const stale=$("stale");
 stale.hidden=!saved||saved===signature();
 stale.textContent=running?"Showing previous results while the calculation runs.":"Input or settings changed. Select Solve to update the results.";
}
$("eq").oninput=preview;
$("eq").onkeydown=e=>{if((e.ctrlKey||e.metaKey)&&e.key==="Enter")$("editor").requestSubmit()};
const target=()=>response.target;
let sections=[];
const plotCache=new Map();
function fold(text, content, className=""){
 const key=sections.push(content)-1;
 return '<details class="'+className+'" data-section="'+key+'"><summary>'+text+'</summary><div></div></details>';
}
$("output").addEventListener("toggle",e=>{
 const item=e.target;
 if(item.dataset.section===undefined||!item.open)return;
 const render=sections[Number(item.dataset.section)];
 requestAnimationFrame(()=>{
   if(!item.isConnected||!item.open||item.dataset.section===undefined)return;
   const body=item.lastElementChild;
   const content=render();
   if(typeof content==="function")content(body);
   else body.innerHTML=content;
   delete item.dataset.section;
   const plot=body.querySelector("[data-plot]");
   if(plot)loadPlot(plot);
 });
},true);
function rankPlotSources(refs){
 const records=new Map();
 for(const ref of refs){
   const [run,index]=ref;
   const source=response.data.runs[run-1]?.families?.find(item=>item.index===index);
   if(source)records.set(ref.join(":"),{ref,source});
 }
 const size=({source})=>source.formula.length+(source.conditions||"").length+
   (source.domain_condition||"").length;
 return [...records.values()].sort((a,b)=>size(a)-size(b)).slice(0,4).map(x=>x.ref)
}
function recordSources(rows){
 return rows.flatMap(r=>r.sources||(r.members||[r]).flatMap(m=>(m.alternatives||[]).flatMap(a=>a.sources)));
}
function fromLogReduction(row){
 const refs=recordSources([row]);
 return refs.length>0&&refs.every(([run])=>response.data.runs[run-1]?.origin==="log_derivative");
}
function sourceRefs(rows){
 return rankPlotSources(recordSources(rows))
}
function compactDefinitions(row){
 const terms=row.compact?.definitions_latex||[];
 return terms.length?'<div class="condition"><span>Notation</span><div class="clauses">'+
   terms.map(math).join("")+'</div></div>':"";
}
const formulaWidths=new ResizeObserver(entries=>{
 for(const {target:panel} of entries){
   const scroll=panel.querySelector(".math");
   const overflow=scroll.scrollWidth>scroll.clientWidth+1;
   panel.querySelector(".formula-scroll-hint").hidden=!overflow;
   if(overflow)scroll.tabIndex=0;
   else scroll.removeAttribute("tabindex");
 }
});

function solution(value,content,refs,copyValue=value){
 const formula=target()+" = "+tex(value).replace(/\((\\[A-Za-z]+|[A-Za-z])\)(?=[/^])/g,"$1");
 const heading='<div class="solution-formula">'+math(formula)+
   '<small class="formula-scroll-hint" hidden>Scroll to read the full formula</small></div>';
 const card=fold(heading,()=>{
   const sources=refs();
   const plot=response.plot_key&&sources.length?'<section class="plot"><h3>Plot</h3><div data-plot="'+
     esc(JSON.stringify(sources))+'" role="status">Preparing plot…</div></section>':"";
   return '<div class="solution-body">'+content()+plot+'</div>';
 },"solution");
 return '<div class="solution-card">'+card+copyButton(target()+" = "+tex(copyValue))+'</div>';
}

function renderCards(container, items, render){
 container.replaceChildren();
 const current=sections;
 let offset=0;
 function batch(){
   if(sections!==current||!container.isConnected)return;
   const until=performance.now()+8;
   let html="";
   while(offset<items.length){
     html+=render(items[offset++]);
     if(performance.now()>=until)break;
   }
   const previous=container.lastElementChild;
   container.insertAdjacentHTML("beforeend",html);
   for(let card=previous?previous.nextElementSibling:container.firstElementChild;card;card=card.nextElementSibling){
     const panel=card.querySelector(".solution-formula");
     if(panel)formulaWidths.observe(panel);
   }
   if(offset<items.length)requestAnimationFrame(batch);
 }
 requestAnimationFrame(batch);
}
function overview(){
 const primary=[],log=[];
 for(const row of response.rows)(fromLogReduction(row)?log:primary).push(row);
 if(!response.rows.length){$("output").innerHTML='<p class="note">The search found no solutions.</p>';return}
 renderCards($("output"),[...log,...primary],row=>{
   const full=row.formula_latex||row.formula;
   return solution(row.compact?.formula_latex||full,()=>branch(row,true),()=>sourceRefs([row]),full);
 });
}
async function loadPlot(box){
 const refs=JSON.parse(box.dataset.plot), key=response.plot_key+box.dataset.plot;
 if(!plotCache.has(key))plotCache.set(key,
   post({tool:"plot",arguments:{key:response.plot_key,sources:refs}}));
 try{
   const result=await plotCache.get(key);
   if(!result.ok){
     plotCache.delete(key);
     plotError(box,result.text||result.error||"Computation failed.");
     return
   }
   if(!result.sample){box.textContent="No plot is available. The solver could not find a parameter set that satisfies this solution’s conditions.";return}
   drawPlot(box,result.sample);
 }catch{plotCache.delete(key);plotError(box,"Could not load the plot.")}
}
function plotError(box,message){
 box.innerHTML='<p class="note">'+esc(message)+'</p><button class="plain" type="button">Retry</button>';
 box.querySelector("button").onclick=()=>{
   box.textContent="Preparing plot…";
   loadPlot(box);
 };
}
function drawPlot(box,sample){
 box.innerHTML='<img class="plot-image" src="'+esc(sample.image)+'" alt="Solution plot">'+
   (sample.parameters.length?'<div class="plot-parameters"><span>Parameters</span><div class="clauses">'+
     sample.parameters.map(math).join("")+'</div></div>':"");
}
function guardSection(parts){
 return parts.map((items,i)=>{
   if(!items.length)return "";
   const title=i?"Restrictions":"Parameters";
   return '<div class="condition'+(i?' restrictions':'')+'"><span>'+title+'</span><div class="clauses">'+items.map(math).join("")+'</div></div>'
 }).join("")
}
function guardCases(f){
 const common=guardSection(f.common);
 if(!f.cases.length)return common;
 return (common?'<h4>Common conditions</h4>'+common:"")+
   '<p class="note">'+(common?"Apply the common conditions and one set below.":"Any one set below is sufficient.")+'</p>' +fold('Alternative sets of conditions',()=>body=>renderCards(body,f.cases,parts=>'<div class="case">'+guardSection(parts)+'</div>'))
}
function branch(f, expanded=false){
 const formula=target()+" = "+tex(f.formula_latex||f.formula);
 const shown=f.compact?target()+" = "+tex(f.compact.formula_latex):formula;
 let body='<div class="branch">'+(expanded?"":'<div class="formula">'+math(shown)+copyButton(formula)+'</div>')+
   compactDefinitions(f);
 if(f.sign_parameter)body+=math(f.sign_parameter+" \\in \\{-1,1\\}");
 else if(f.correlated_signs)body+='<p class="note">Use the upper signs together or the lower signs together.</p>';
 else if(f.paired&&!f.upper_sign)body+='<p class="note">Both signs are allowed. Use signs consistently throughout the formula.</p>';
 if(f.common)body+=guardCases(f);
 else for(const [i,c] of (f.alternatives||[]).entries()){
   const [run,id]=c.sources[0],source=response.data.runs[run-1].families.find(x=>x.index===id);
   if(f.alternatives.length>1)body+='<h4>Case '+(i+1)+'</h4>';
   for(const [key,name] of [["conditions","Parameters and restrictions"],["domain_condition","Restrictions"],["reality_condition","Reality conditions"]]){
     if(!source[key]||source[key]==="True")continue;
     const text=source[key+"_latex"];
     if(!text){body+='<pre>'+esc(source[key])+'</pre>';continue}
     const chunks=/\\(lor|vee|text|begin)|\|\|/.test(text)?[text]:[...new Set(text.split(",\\quad "))];
     const grid=items=>'<div class="clauses restriction-list">'+items.map(math).join("")+'</div>';
     body+='<div class="condition restrictions"><span>'+name+'</span>'+grid(chunks.slice(0,8))+'</div>';
     if(chunks.length>8)body+='<details><summary>Additional restrictions ('+(chunks.length-8)+')</summary>'+grid(chunks.slice(8))+'</details>'
   }
 }
 return body+'</div>'
}
function display(){
 formulaWidths.disconnect();actions.length=0;sections=[];plotCache.clear();overview()
}
function show(data,key){
 const lookup=new Map(data.data.families.map(f=>[f.index,f]));
 data.rows=data.data[data.solution_group_key]?.map(g=>{
   const members=g.indices.map(i=>lookup.get(i));
   return {...members[0],...g,members,paired:g.paired??(!("formula" in g)&&members.length>1)}
 })||data.data.families.map(f=>({...f,members:[f]}));
 response=data; saved=key;
 $("intro").hidden=true;$("results").hidden=false;
 const {status,unresolved_count,failures,runs}=data.data;
 const incomplete=$("incomplete");
 incomplete.hidden=!(status==="Partial"||unresolved_count>0||failures?.length);
 incomplete.open=false;
 const reasons=[];
 for(const run of runs||[]){
   const label=flowNames[run.flow]||"Custom simplest equation";
   if(!run.ok)reasons.push(label+". "+(run.exception==="EngineTimeoutError"?"The attempt timed out.":"The attempt failed."));
   if(!run.unresolved_count)continue;
   const messages=new Set((run.unresolved_reasons||[]).map(reason=>{
     if(reason.Reason==="TimeLimit")return reason.Stage==="Verification"?
       "Formula verification timed out.":"The calculation timed out.";
     if(["VerifyFormula","VerifyEquilibrium"].includes(reason.Operation))return "Substitution did not verify the formula.";
     if(["AuxiliarySolution","ExplicitAuxiliaryFormula"].includes(reason.Operation))return "No explicit solution for the simplest equation was found.";
     return "Some formulas could not be derived or verified.";
   }));
   if(!messages.size)messages.add("Some formulas could not be derived or verified.");
   for(const message of messages)reasons.push(label+". "+message);
 }
 $("incompleteReasons").innerHTML=[...new Set(reasons)].map(reason=>'<li>'+esc(reason)+'</li>').join("");
 display();preview()
}
function download(blob, extension){
 const url=URL.createObjectURL(blob), link=document.createElement("a");
 link.href=url;link.download="solutions."+extension;link.click();
 setTimeout(()=>URL.revokeObjectURL(url),1000);
}
const exportMenu=$("exportMenu");

if(!CSS.supports("top","anchor(bottom)")){
 const placeExportMenu=()=>{
   if(!exportMenu.matches(":popover-open"))return;
   const trigger=$("export").getBoundingClientRect();
   const {offsetWidth:width,offsetHeight:height}=exportMenu;
   const left=Math.max(8,Math.min(trigger.right-width,window.innerWidth-width-8));
   const below=trigger.bottom+6;
   const top=below+height<=window.innerHeight-8?below:Math.max(8,trigger.top-height-6);
   Object.assign(exportMenu.style,{left:left+"px",top:top+"px"});
 };
 exportMenu.addEventListener("beforetoggle",event=>{
   if(event.newState==="open")requestAnimationFrame(placeExportMenu);
 });
 window.addEventListener("scroll",placeExportMenu,{passive:true});
 window.addEventListener("resize",placeExportMenu);
}

$("exportTex").onclick=()=>{
 exportMenu.hidePopover();
 download(new Blob([response.latex],{type:"text/x-tex"}),"tex");
};
$("exportPdf").onclick=async()=>{
 const button=$("exportPdf"), status=$("exportStatus");
 exportMenu.hidePopover();
 button.disabled=true;status.textContent="Compiling PDF…";
 try{
   const result=await fetch("/api/call",{method:"POST",
     headers:{"Content-Type":"application/json","X-SEM-Token":config.token},
     body:JSON.stringify({tool:"export_pdf",arguments:{key:response.plot_key}})});
   if(!result.ok)throw Error((await result.json()).text);
   download(await result.blob(),"pdf");
   status.textContent="";
 }catch(error){status.textContent=error.message}
 finally{button.disabled=false}
};
$("history").addEventListener("toggle",event=>{if(event.newState==="open")loadHistory()});
async function loadHistory(){
 const box=$("historyEntries");
 box.textContent="Loading calculations…";
 try{
   const result=await post({tool:"history"});
   if(!result.ok)throw Error(result.text);
   box.innerHTML=result.entries.map(entry=>{
     const date=new Date(entry.created.replace(" ","T")+"Z");
     return '<button class="history-entry" type="button" data-calculation="'+entry.id+'"><span>'+
       esc(entry.equation)+'</span><small>'+esc(date.toLocaleString("en"))+'</small></button>';
   }).join("")||'<p class="note">Recent calculations will appear here.</p>';
 }catch(error){box.textContent=error.message}
}
async function openCalculation(button){
 if(running)return;
 button.disabled=true;
 try{
   const result=await post({tool:"history_open",arguments:{id:Number(button.dataset.calculation)}});
   if(!result.ok)throw Error(result.text);
   if(running)return;
   const {equation,ode_target,...options}=result.options;
   prefs={...prefs,...options};
   $("eq").value=equation;
   $("history").hidePopover();
   renderPrefs();
   show(result,signature());
   banner("");
 }catch(error){$("historyEntries").textContent=error.message}
 finally{button.disabled=false}
}
function loadExample(example){
 $("preferences").reset();
 $("flowPreferences").reset();
 prefs=readPrefs();
 prefs.auxiliaries=example.flows||[example.flow];
 prefs.is_pde=!!example.is_pde;
 prefs.assumptions=example.assumptions||"True";
 prefs.target=example.target||"";
 $("eq").value=example.equation;
 renderPrefs();
 $("eq").focus();
}

const guideExample=examples.find(example=>example.id==="linear");
const guideStorageKey="sem-page-tour-seen";
const solveGuideStep=2;
let guideTour;

function guideCanShowResults(){
 return !$("results").hidden && saved===signature();
}

function openGuide(){
 const createTour=window.driver?.js?.driver;
 if(!createTour || guideTour?.isActive())return;
 guideTour=createTour({
   animate:false,
   showProgress:true,
   stagePadding:5,
   stageRadius:9,
   overlayOpacity:.5,
   popoverClass:"sem-tour",
   disableActiveInteraction:true,
   steps:[
     {element:"#eq",disableActiveInteraction:false,popover:{
       title:"Enter an equation",
       description:"Type LaTeX or Wolfram Language here. For a PDE, choose Traveling wave above the field."+math(guideExample.equation),
       side:"bottom",align:"start",
       onPopoverRender:({footerButtons})=>{
         const button=document.createElement("button");
         button.type="button";
         button.className="guide-example-button";
         button.textContent="Load example";
         button.onclick=()=>{
           loadExample(guideExample);
           requestAnimationFrame(()=>guideTour?.refresh());
         };
         footerButtons.prepend(button);
       }
     }},
     {element:'[data-open="simplestEquations"]',popover:{
       title:"Choose the simplest equations",
       description:"Open these settings to choose the auxiliary equations to try. The linear example uses the Linear option. Use the separate Settings button for search options.",
       side:"bottom",align:"start"
     }},
     {element:"#solve",disableActiveInteraction:false,popover:{
       title:"Solve the equation",
       description:"Run the search to find symbolic solutions. You can continue to the results once the calculation finishes.",
       side:"bottom",align:"end",
       onPopoverRender:({nextButton})=>{
         nextButton.textContent=guideCanShowResults()?"View results":"Solve";
         nextButton.disabled=running;
       },
       onNextClick:(_element,_step,{driver})=>{
         if(running)return;
         if(guideCanShowResults())driver.moveNext();
         else $("editor").requestSubmit();
       }
     }},
     {element:()=>document.querySelector("#output .solution > summary")||document.querySelector("#results .resultbar"),popover:{
       title:"Read the solutions",
       description:"Open any solution to see its conditions and a plot for one valid parameter set.",
       side:"top",align:"start"
     }},
     {element:"#export",popover:{
       title:"Export",
       description:"Open the menu to download the LaTeX source or a compiled PDF.",
       side:"bottom",align:"end"
     }},
     {element:"#historyButton",popover:{
       title:"Reopen a calculation",
       description:"History keeps your five latest calculations. Select one to reopen its equation, settings and results. You can replay this tour from Help.",
       side:"bottom",align:"start"
     }}
   ]
 });
 guideTour.drive();
 try{localStorage.setItem(guideStorageKey,"1")}catch{}
}

document.addEventListener("click",e=>{
 const b=e.target.closest("button");if(!b)return;
 const d=b.dataset;
 if(d.open==="help")openGuide();
 else if(d.open){
   if(d.open==="settings"||d.open==="simplestEquations")renderPrefs();
   $(d.open).showModal();
 }
  if(d.calculation)openCalculation(b);
 if(b.classList.contains("close"))b.closest("dialog").close();
 if(d.example!==undefined){
   if($("examples").open)$("examples").close();
   loadExample(examples[+d.example]);
 }

 if(d.copy!==undefined)copy(actions[+d.copy]);
});
async function post(req,onProgress){
 const headers={"Content-Type":"application/json","X-SEM-Token":config.token};
 if(req.tool==="sem_solve")headers.Accept="application/x-ndjson";
 const res=await fetch("/api/call",{method:"POST",headers,body:JSON.stringify(req)});
 if(!res.ok)throw Error("The server is unavailable. Reload the page.");
 if(!res.headers.get("Content-Type")?.includes("application/x-ndjson"))return res.json();
 const reader=res.body.pipeThrough(new TextDecoderStream()).getReader();
 let buffer="";
 try{
   for(;;){
     const {value,done}=await reader.read();
     if(done)break;
     buffer+=value;
     const lines=buffer.split("\n");buffer=lines.pop();
     for(const line of lines){
       if(!line)continue;
       const event=JSON.parse(line);
       if(event.result)return event.result;
       if(event.progress)onProgress?.(event.progress);
     }
   }
 }finally{reader.releaseLock()}
 throw Error("The connection closed before the calculation finished.");
}
async function solve(){
 if(running)return;
 if(!$("eq").value.trim()){$("eq").focus();banner("Enter an equation to solve.",true);return}
 const equation=$("eq").value.trim(), key=signature();
 const args={equation,...prefs};
 args.target=args.target||(args.is_pde?"u[x,t]":(equation.match(/\b([uyw])(?:'+|\[)/)?.[1]||"u")+"["+args.variable+"]");
 if(args.is_pde)args.ode_target="y["+args.variable+"]";
 const started=Date.now();
 running=true; $("solve").disabled=true;
 updateResultState();
 banner("Starting calculation…");
 const phase=$("status").firstChild;
 let completed=0;
 const onProgress=event=>{
   const name=flowNames[event.flow]||"custom equation";
   if(event.phase==="connected")phase.textContent="Preparing solver…";
   else if(event.phase==="started"){
     phase.textContent=(event.action==="scan_plan"?"Planning search · ":"Searching · ")+name;
   }else if(event.phase==="finished"&&event.action==="solve"){
     completed++;
     phase.textContent="Collecting results…";
     attempts.textContent=" · "+completed+(completed===1?" attempt":" attempts")+" completed";
   }
 };
 const elapsed=document.createElement("span");
 elapsed.setAttribute("aria-hidden","true");
 const attempts=document.createElement("span");
 $("status").append(attempts,elapsed);
 const timer=setInterval(()=>{
   const seconds=Math.floor((Date.now()-started)/1000);
   const minutes=Math.floor(seconds/60);
   elapsed.textContent=" · "+(minutes?minutes+" min ":"")+(seconds%60)+" s";
 },1000);
 try{
  const result=await post({tool:"sem_solve",arguments:args},onProgress);
  if(!result.ok)throw Error(result.text||"The calculation failed.");
  show(result,key);
  banner(result.history_error||"",!!result.history_error);
  return true;
 }catch(err){banner(err.message,true)}
 finally{clearInterval(timer);running=false;$("solve").disabled=false;updateResultState()}
}
$("editor").onsubmit=async e=>{
 e.preventDefault();
 if(running)return;
 const tour=guideTour;
 const atSolve=tour?.isActive() && tour.getActiveIndex()===solveGuideStep;
 const result=await solve();
 if(!atSolve || !tour.isActive() || tour.getActiveIndex()!==solveGuideStep)return;
 if(result)requestAnimationFrame(()=>{
   if(tour.isActive() && tour.getActiveIndex()===solveGuideStep)tour.moveNext();
 });
 else tour.destroy();
};
if(config.initial)$("eq").value=config.initial;
preview();
if(config.initial)post({tool:"last"}).then(r=>{
 if(saved||running||!r.ok||$("eq").value!==config.initial)return;
 if(r.initial_options){
   const auxiliaries=[...new Set(r.initial_options.auxiliaries.map(flow=>normalizedPresets[flow]??flow))];
   prefs={...prefs,...r.initial_options,auxiliaries};
   renderPrefs()
 }
 show(r,signature())
}).catch(()=>{if(!running&&!saved)banner("Could not load the saved result",true)});

setTimeout(()=>post({tool:"warm_plot"}).catch(()=>{}),600);

let guideSeen=false;
try{guideSeen=localStorage.getItem(guideStorageKey)==="1"}catch{}
if(!guideSeen)requestAnimationFrame(openGuide);
