const el = id => document.getElementById(id);
const {cos, sin, cosh, tanh} = Math;

// Analytic focusing mKdV breather, sampled in the same order as the README.
const a = 1.65, d = .53;
for (let i = 0; i < 33; i++) {
  const t = .74 * (i / 32 - .5);
  let line = "";
  for (let j = 0; j <= 640; j++) {
    const x = (j - 320) / 37;
    const phase = a * (x + (a*a - 3*d*d)*t);
    const envelope = d * (x + (3*a*a - d*d)*t);
    const h = d / cosh(envelope);
    const f = h * sin(phase) / a;
    const u = 2 * (h*cos(phase) - d*f*tanh(envelope)) / (1 + f*f);
    line += j + "," + (100 + i*6.6 - 94*u).toFixed(2) + " ";
  }
  const color = i >= 13 && i <= 19 ? "#ffae70" : "rgb(" + [130+2*i,159+2*i,190+1.4*i].join(",") + ")";
  el("art").insertAdjacentHTML("beforeend", '<polygon points="' + line + '640,415 0,415" fill="#17191e"/><polyline fill="none" stroke="' + color + '" stroke-width="1.55" points="' + line + '"/>');
}

function draw() {
  const k = +el("width").value, b = +el("level").value;
  el("k").textContent = k.toFixed(2);
  el("b").textContent = b.toFixed(2);
  el("speed").textContent = (6*b + 4*k*k).toFixed(2);
  let marks = "", line = "";
  for (const y of [0, 2, 4]) {
    const py = 185 - 34*y;
    marks += '<path d="M32 ' + py + 'h458" stroke="#525961"/><text x="8" y="' + (py+5) + '">' + y + '</text>';
  }
  for (let j = 0; j <= 458; j++) {
    const x = (j - 229) / 45.8;
    const u = b + 2*k*k / cosh(k*x)**2;
    line += (32+j) + "," + (185 - 34*u).toFixed(2) + " ";
  }
  el("plot").innerHTML = '<g fill="#c6d2de" font-size="16">' + marks +
    '<text x="32" y="227">−5</text><text x="244" y="227">x = 0</text><text x="480" y="227">5</text></g>' +
    '<polyline points="' + line + '" stroke="#ffae70" stroke-width="3" fill="none"/>';
}
for (const id of ["width", "level"]) el(id).oninput = draw;
el("reset").onclick = () => {
  el("width").value = 1;
  el("level").value = 0;
  draw();
};
draw();

const choices = document.querySelectorAll(".choices button");
const panes = document.querySelectorAll("#options article");
choices.forEach((button, i) => button.onclick = () => {
  choices.forEach((item, j) => {
    item.setAttribute("aria-pressed", i === j);
    panes[j].hidden = i !== j;
  });
  el("copy").textContent = "Copy to clipboard";
});
el("copy").onclick = async () => {
  const code = document.querySelector("article:not([hidden]) pre");
  try {
    await navigator.clipboard.writeText(code.textContent);
    el("copy").textContent = "Copied";
  } catch {
    const range = document.createRange();
    range.selectNodeContents(code);
    window.getSelection().removeAllRanges();
    window.getSelection().addRange(range);
    el("copy").textContent = "Text selected — copy manually";
  }
};
