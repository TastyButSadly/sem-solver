"""A clean local web page: type an equation in LaTeX or Wolfram syntax, inspect verified cards.

Uses only the Python standard library. Listens on 127.0.0.1 and requires a per-run secret
token plus a matching ``Host`` header. KaTeX is loaded opportunistically from CDN for pretty
equation rendering; if offline, the page falls back cleanly to raw LaTeX blocks.
"""

from __future__ import annotations

import json
import secrets
import threading
import webbrowser
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from typing import Any

from .errors import SemError
from .examples import EXAMPLES
from .formatters import STATUS_LABELS
from .models import AUX_PRESETS
from .solver import Solver

_PAGE = """<!doctype html><html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1"><title>SimplestEquation</title>
<link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.css" crossorigin="anonymous">
<script defer src="https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.js" crossorigin="anonymous"></script>
<style>
body{font:15px/1.5 system-ui,-apple-system,sans-serif;max-width:960px;margin:2rem auto;padding:0 1rem;color:#1b1f23;background:#fafbfc}
h1{font-size:1.55rem;margin-bottom:.25rem} h3{margin-top:1.5rem}
.panel{background:#fff;border:1px solid #e1e4e8;border-radius:10px;padding:1.2rem;box-shadow:0 1px 2px rgba(0,0,0,.03)}
label{display:block;margin:.7rem 0 .2rem;font-weight:600;font-size:.92rem}
input,select,textarea{width:100%;box-sizing:border-box;padding:.5rem .6rem;font:inherit;border:1px solid #c8cfd6;border-radius:6px;background:#fff}
textarea{font-family:ui-monospace,Consolas,monospace} .row{display:flex;gap:1rem;flex-wrap:wrap}.row>div{flex:1;min-width:180px}
button{margin:.9rem .45rem 0 0;padding:.55rem 1.1rem;font:inherit;font-weight:600;border:0;border-radius:6px;background:#2457c5;color:#fff;cursor:pointer}
button.alt{background:#e8ecf4;color:#1b1f23} button.sm{margin:0 0 0 .4rem;padding:.22rem .6rem;font-size:.82rem}
button:disabled{opacity:.5;cursor:not-allowed}
.card{background:#fff;border:1px solid #d9dfe6;border-radius:8px;padding:1rem 1.1rem;margin:.8rem 0}
.card-head{display:flex;justify-content:space-between;align-items:center;gap:.5rem;margin-bottom:.4rem}
.badge{display:inline-block;padding:.15rem .55rem;border-radius:999px;font-size:.78rem;font-weight:600;background:#e6f4ea;color:#137333}
.badge.warn{background:#fef7e0;color:#b06000} .badge.err{background:#fce8e6;color:#c5221f}
.math{padding:.6rem .75rem;margin:.35rem 0;background:#f8f9fb;border:1px solid #e5e8ec;border-radius:6px;overflow:auto;font-family:ui-monospace,Consolas,monospace;font-size:.92rem}
pre{background:#f5f6f8;border:1px solid #e5e8ec;padding:.75rem;border-radius:6px;overflow:auto;white-space:pre-wrap;margin:.4rem 0;font-size:.88rem}
.meta{font-size:.88rem;color:#444;margin:.3rem 0}
.checks{display:flex;gap:1.5rem;flex-wrap:wrap;margin-top:.6rem}
.checks label{display:inline-flex;align-items:center;gap:.4rem;font-weight:400;margin:0}
details{margin-top:.6rem} summary{cursor:pointer;font-weight:600;font-size:.9rem;color:#2457c5}
small{color:#586069}
</style></head><body>
<h1>SimplestEquation <small>local symbolic solver</small></h1>
<div class="panel">
<div class="row"><div><label>Quick examples</label><select id="ex"><option value="">- choose an example -</option>__EXOPTS__</select></div>
<div><label for="infmt">Input syntax</label><select id="infmt"><option value="auto">Auto (LaTeX or Wolfram)</option><option value="latex">LaTeX</option><option value="wolfram">Wolfram</option></select></div></div>
<label for="eq">Equation</label>
<textarea id="eq" rows="2">u'' - 2 u^3 + 2 u = 0</textarea>
<small>LaTeX examples: <code>u'' - 2 u^3 + 2 u = 0</code>, <code>u_t + a u u_x + c u_{xxx} = 0</code>, <code>\\frac{d^2 u}{dz^2} - 2 u^3 + 2 u = 0</code></small>
<div class="row"><div><label for="aux">Simplest equation</label>
<select id="aux">__AUXOPTS__</select></div>
<div><label for="ans">Ansatz</label><input id="ans" value="auto"></div>
<div><label for="coef">Coefficients</label><input id="coef" placeholder="a0, a1 (optional for auto)"></div></div>
<label for="asm">Parameter assumptions</label><input id="asm" value="True" placeholder="a != 0 &amp;&amp; c != 0">
<div class="checks">
<label><input type="checkbox" id="pde" style="width:auto"> This is a PDE</label>
<label><input type="checkbox" id="logs" style="width:auto"> Show derivation steps (logs)</label>
</div>
<button id="go">Solve</button>
<button class="alt" id="bal">Which ansatz? (pole balance)</button>
<button class="alt" id="copyBody" disabled>Copy \\input body</button>
<button class="alt" id="copyMd" disabled>Copy Markdown</button>
<button class="alt" id="tex" disabled>Download .tex</button>
</div>
<h3>Result</h3>
<div id="out"><pre>Press <b>Solve</b>. The first run takes a few seconds while Wolfram starts.</pre></div>
<script>
const TOKEN="__TOKEN__", EX=__EXJSON__, SL=__STATUSJSON__;
let lastTex="", lastBody="", lastMd="", copyBuf=[];
const $=id=>document.getElementById(id);
const esc=s=>String(s??"").replace(/[&<>]/g,c=>({"&":"&amp;","<":"&lt;",">":"&gt;"}[c]));
function copyIdx(i){navigator.clipboard.writeText(copyBuf[i]||"");}
function mathBlock(tex){return '<div class="math" data-tex="'+esc(tex)+'">$$ '+esc(tex)+' $$</div>';}
function hydrateMath(root){
 if(!window.katex)return;
 for(const el of root.querySelectorAll(".math[data-tex]")){
   try{window.katex.render(el.getAttribute("data-tex"),el,{displayMode:true,throwOnError:false});}catch(_){}
 }}
function useAnsatz(rel,coeffs){$("ans").value=rel;$("coef").value=(coeffs||[]).join(", ");call("sem_solve");}
$("ex").onchange=e=>{const x=EX[e.target.value]; if(!x)return; const a=x.arguments;
 $("eq").value=a.equation; $("infmt").value=a.input_format||"auto"; $("aux").value=a.auxiliary_equation||"riccati";
 $("ans").value=a.ansatz||"auto"; $("coef").value=a.coefficients||""; $("asm").value=a.assumptions||"True"; $("pde").checked=!!a.is_pde;};
function badgeClass(st){if(st==="Verified")return "badge"; if(st==="ResidualVerified")return "badge warn"; return "badge err";}
function renderPoleBalance(d){
 let html='<div class="card"><div class="meta"><b>Reduced ODE</b></div>'+mathBlock(d.reduced_ode_latex||d.reduced_ode);
 for(const b of (d.pole_balance||[])){
   html+='<div class="meta">&bull; Pole order <b>'+esc(b.order)+'</b>: <code>'+esc(b.leading_equation)+'</code> &nbsp;(Fuchs: <code>'+esc(b.fuchs_indices)+'</code>)</div>';
 }
 html+='</div>';
 const sugg=d.suggested_ansatzes||[];
 if(sugg.length){
   html+='<div class="card"><b>Suggested ansatzes</b>';
   for(const a of sugg){
     const idx=copyBuf.length; copyBuf.push({rel:a.relation,coeffs:a.coefficients});
     html+='<div class="card-head" style="margin-top:.5rem"><div>(order '+esc(a.pole_order)+') <code>'+esc(a.relation)+'</code>'
       +' <small>coeffs: '+esc((a.coefficients||[]).join(", "))+'</small></div>'
       +'<button class="sm" onclick="useAnsatz(copyBuf['+idx+'].rel,copyBuf['+idx+'].coeffs)">Use &amp; Solve</button></div>';
   }
   html+='</div>';
 }
 return html;}
function renderCards(j){
 const box=$("out"); copyBuf=[];
 if(!j.ok||!j.data){box.innerHTML="<pre>"+esc(j.markdown||j.text)+"</pre>";return;}
 const d=j.data;
 if(d.action==="pole_balance"){box.innerHTML=renderPoleBalance(d);hydrateMath(box);return;}
 if(!d.families){box.innerHTML="<pre>"+esc(j.markdown||j.text)+"</pre>";return;}
 let html='<div class="card"><div class="meta"><b>Equation</b></div>';
 html+=mathBlock(d.reduced_ode_latex||d.reduced_ode);
 if(d.auxiliary_equation_latex) html+='<div class="meta"><b>Auxiliary</b></div>'+mathBlock(d.auxiliary_equation_latex);
 html+='<div class="meta"><b>Ansatz:</b> <code>'+esc(d.ansatz)+'</code> &nbsp;|&nbsp; <b>Status:</b> <span class="badge">'+esc(d.status)+'</span> &nbsp;<b>Coverage:</b> '+esc(d.coverage)+' &nbsp;<b>Unresolved:</b> '+esc(d.unresolved_count)+'</div>'
   +'<div class="meta"><small>Completeness holds only inside the chosen ansatz and auxiliary equation.</small></div></div>';
 for(const f of d.families){
   const tex=f.formula_latex||f.formula;
   const idx=copyBuf.length; copyBuf.push("$$ u(z) = "+tex+" $$");
   const label=SL[f.status]||f.status;
   html+='<div class="card"><div class="card-head"><div><b>Family '+esc(f.index)+'</b> <span class="'+badgeClass(f.status)+'">'+esc(label)+'</span></div>'
     +'<button class="alt sm" onclick="copyIdx('+idx+')">Copy LaTeX</button></div>';
   html+=mathBlock("u(z) = "+tex);
   html+='<div class="meta"><b>Wolfram:</b> <code>'+esc(f.formula)+'</code></div>';
   if(f.conditions && f.conditions!=="True") html+='<div class="meta"><b>Conditions:</b> <code>'+esc(f.conditions_latex||f.conditions)+'</code></div>';
   if(f.domain_condition && f.domain_condition!=="True") html+='<div class="meta"><b>Domain:</b> <code>'+esc(f.domain_condition_latex||f.domain_condition)+'</code></div>';
   if(f.integration_constants && f.integration_constants.length) html+='<div class="meta"><b>Free constants:</b> '+esc(f.integration_constants.join(", "))+'</div>';
   html+='</div>';
 }
 if(d.steps || (d.unresolved && d.unresolved.length)){
   html+='<div class="card"><details open><summary>Derivation steps &amp; unresolved log</summary>';
   if(d.steps) html+='<pre>'+esc(d.steps)+'</pre>';
   if(d.unresolved && d.unresolved.length) html+='<pre>Unresolved:\n'+esc(d.unresolved.join("\n"))+'</pre>';
   html+='</details></div>';
 }
 box.innerHTML=html; hydrateMath(box);}
async function call(tool){
 const eq=$("eq").value, pde=$("pde").checked, fmt=$("infmt").value;
 const args={equation:eq,input_format:fmt,is_pde:pde,target:pde?"u[x,t]":(tool==="sem_pole_balance"?"y[z]":"u[z]"),
  auxiliary_equation:$("aux").value,assumptions:$("asm").value};
 if(/y\\[z\\]/.test(eq)&&!pde)args.target="y[z]";
 if(tool==="sem_solve"){args.ansatz=$("ans").value;args.coefficients=$("coef").value;args.include_latex=true;args.include_logs=$("logs").checked;}
 $("out").innerHTML="<pre>Working...</pre>"; $("go").disabled=$("bal").disabled=true;
 try{const r=await fetch("/api/call",{method:"POST",headers:{"Content-Type":"application/json","X-SEM-Token":TOKEN},
   body:JSON.stringify({tool,arguments:args})}); const j=await r.json();
  renderCards(j); lastTex=j.latex||""; lastBody=j.latex_content||""; lastMd=j.markdown||j.text||"";
  $("tex").disabled=!lastTex; $("copyBody").disabled=!lastBody; $("copyMd").disabled=!lastMd;
 }catch(e){$("out").innerHTML="<pre>Request failed: "+esc(e)+"</pre>";}
 $("go").disabled=$("bal").disabled=false;}
$("go").onclick=()=>call("sem_solve");
$("bal").onclick=()=>call("sem_pole_balance");
$("copyBody").onclick=()=>navigator.clipboard.writeText(lastBody);
$("copyMd").onclick=()=>navigator.clipboard.writeText(lastMd);
$("tex").onclick=()=>{const a=document.createElement("a");a.href=URL.createObjectURL(new Blob([lastTex],{type:"text/plain"}));a.download="solutions.tex";a.click();};
</script></body></html>"""


def _render(token: str) -> bytes:
    ex_opts = "".join(f'<option value="{k}">{v["title"]}</option>' for k, v in EXAMPLES.items())
    aux_opts = "".join(f"<option>{p}</option>" for p in AUX_PRESETS)

    page = (
        _PAGE.replace("__EXOPTS__", ex_opts)
        .replace("__AUXOPTS__", aux_opts)
        .replace("__TOKEN__", token)
        .replace("__EXJSON__", json.dumps(EXAMPLES))
        .replace("__STATUSJSON__", json.dumps(STATUS_LABELS))
    )
    return page.encode("utf-8")


def make_handler(solver: Solver, token: str, port: int):
    allowed_hosts = {f"127.0.0.1:{port}", f"localhost:{port}"}

    class Handler(BaseHTTPRequestHandler):
        server_version = "SimplestEquationWeb"

        def log_message(self, *_: Any) -> None:
            pass

        def _send(self, code: int, body: bytes, ctype: str) -> None:
            self.send_response(code)
            self.send_header("Content-Type", ctype)
            self.send_header("Content-Length", str(len(body)))
            self.send_header("Cache-Control", "no-store")
            self.send_header("X-Content-Type-Options", "nosniff")
            self.end_headers()
            self.wfile.write(body)

        def _host_ok(self) -> bool:
            return self.headers.get("Host", "") in allowed_hosts

        def do_GET(self) -> None:  # noqa: N802
            if self.path in ("/", "/index.html") and self._host_ok():
                self._send(200, _render(token), "text/html; charset=utf-8")
            else:
                self._send(404, b"not found", "text/plain")

        def do_POST(self) -> None:  # noqa: N802
            if self.path != "/api/call" or not self._host_ok() or self.headers.get("X-SEM-Token") != token:
                self._send(403, b"forbidden", "text/plain")
                return
            try:
                length = int(self.headers.get("Content-Length", "0"))
                req = json.loads(self.rfile.read(min(length, 1_000_000)) or b"{}")
                result = solver.call(req["tool"], req.get("arguments", {}))
                payload = {
                    "ok": result.ok,
                    "text": result.to_text(),
                    "markdown": result.to_markdown(),
                    "latex_content": result.latex_content or "",
                    "latex": result.latex_document or result.latex_content or "",
                    "data": result.data,
                }
            except SemError as exc:
                msg = f"Error: {exc}" + (f"\nHow to fix: {exc.hint}" if exc.hint else "")
                payload = {"ok": False, "text": msg, "markdown": msg, "latex_content": "", "latex": "", "data": None}
            except (KeyError, ValueError, TypeError) as exc:
                msg = f"Bad request: {exc}"
                payload = {"ok": False, "text": msg, "markdown": msg, "latex_content": "", "latex": "", "data": None}
            self._send(200, json.dumps(payload).encode("utf-8"), "application/json")

    return Handler


def serve(port: int = 8765, open_browser: bool = True, solver: Solver | None = None) -> int:
    token = secrets.token_urlsafe(24)
    httpd = ThreadingHTTPServer(("127.0.0.1", port), make_handler(solver or Solver(), token, port))
    url = f"http://127.0.0.1:{port}/"
    print(f"SimplestEquation is running at {url}   (press Ctrl+C to stop)")
    if open_browser:
        threading.Timer(0.5, lambda: webbrowser.open(url)).start()
    try:
        httpd.serve_forever()
    except KeyboardInterrupt:
        print("\nStopped.")
    finally:
        httpd.server_close()
    return 0
