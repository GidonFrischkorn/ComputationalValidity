// Print a reveal.js deck to PDF via the Chrome DevTools protocol (no npm deps).
// Usage: node cdp_pdf.mjs <url> <out.pdf> [port]
import { spawn } from "node:child_process";
import { writeFileSync, mkdtempSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const [url, out, portArg] = process.argv.slice(2);
const port = Number(portArg || 9333);
const chrome = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
const profile = mkdtempSync(join(tmpdir(), "cdp-"));
const proc = spawn(chrome, ["--headless=new", "--disable-gpu", `--remote-debugging-port=${port}`,
  `--user-data-dir=${profile}`, "--allow-file-access-from-files", "about:blank"], { stdio: "ignore" });
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

let wsUrl;
for (let i = 0; i < 60 && !wsUrl; i++) {
  try {
    const list = await (await fetch(`http://127.0.0.1:${port}/json/list`)).json();
    wsUrl = list.find((t) => t.type === "page")?.webSocketDebuggerUrl;
  } catch { /* not up yet */ }
  if (!wsUrl) await sleep(250);
}
if (!wsUrl) { console.error("no debugger"); proc.kill(); process.exit(1); }

const ws = new WebSocket(wsUrl);
await new Promise((r) => ws.addEventListener("open", r));
let id = 0; const pending = new Map();
ws.addEventListener("message", (ev) => {
  const m = JSON.parse(ev.data);
  if (m.id && pending.has(m.id)) { pending.get(m.id)(m); pending.delete(m.id); }
});
const send = (method, params = {}) => new Promise((res) => {
  const i = ++id; pending.set(i, res); ws.send(JSON.stringify({ id: i, method, params }));
});
const evalJS = async (expr) => (await send("Runtime.evaluate", { expression: expr, returnByValue: true })).result?.result?.value;

await send("Page.enable");
await send("Emulation.setEmulatedMedia", { media: "print" });
await send("Page.navigate", { url });
let pages = 0;
for (let i = 0; i < 240; i++) {
  await sleep(500);
  pages = await evalJS("document.querySelectorAll('.pdf-page').length");
  const ready = await evalJS("!!(window.Reveal && Reveal.isReady && Reveal.isReady())");
  if (ready && pages > 0) break;
}
await sleep(3000); // let images and fonts settle
pages = await evalJS("document.querySelectorAll('.pdf-page').length");
console.log("pdf-page elements:", pages);
const r = await send("Page.printToPDF", { preferCSSPageSize: true, printBackground: true,
  displayHeaderFooter: false, marginTop: 0, marginBottom: 0, marginLeft: 0, marginRight: 0 });
if (!r.result?.data) { console.error("printToPDF failed", JSON.stringify(r.error)); proc.kill(); process.exit(1); }
writeFileSync(out, Buffer.from(r.result.data, "base64"));
console.log("wrote", out);
ws.close(); proc.kill(); process.exit(0);
