// Screenshot slides of a rendered reveal.js deck in screen mode (not print),
// at a given build step, via the Chrome DevTools protocol (no npm deps).
// Usage: node --experimental-websocket tools/screenshot_slides.mjs <file-url> <outdir> <spec> [spec ...]
//   spec = <slide>[.<below>][:<fragment>]  slide is 1-based (1 = title); below
//   counts the slides nested under it (backups: 34.1, 34.2, ...); fragment is the
//   last fragment index shown (0-based); omitted = all fragments shown.
import { spawn } from "node:child_process";
import { writeFileSync, mkdtempSync, mkdirSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const [url, outdir, ...specs] = process.argv.slice(2);
const port = 9347;
const chrome = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
const profile = mkdtempSync(join(tmpdir(), "cdp-"));
mkdirSync(outdir, { recursive: true });
const proc = spawn(chrome, ["--headless=new", "--disable-gpu", `--remote-debugging-port=${port}`,
  `--user-data-dir=${profile}`, "--allow-file-access-from-files", "--window-size=1280,720", "about:blank"], { stdio: "ignore" });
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
await send("Emulation.setDeviceMetricsOverride", { width: 1280, height: 720, deviceScaleFactor: 1, mobile: false });
await send("Page.navigate", { url });
for (let i = 0; i < 240; i++) {
  await sleep(500);
  if (await evalJS("!!(window.Reveal && Reveal.isReady && Reveal.isReady())")) break;
}
await sleep(2000);
for (const spec of specs) {
  const [s, f] = spec.split(":");
  const frag = f === undefined ? 99 : Number(f);
  const [hs, vs] = s.split("."); // "34.4" = fourth slide below horizontal slide 34
  await evalJS(`Reveal.slide(${Number(hs) - 1}, ${vs === undefined ? 0 : Number(vs)}, ${frag})`);
  await sleep(900); // fade transition
  const r = await send("Page.captureScreenshot", { format: "png" });
  const name = `s${String(s).replace(".", "_").padStart(2, "0")}${f === undefined ? "" : "_f" + f}.png`;
  writeFileSync(join(outdir, name), Buffer.from(r.result.data, "base64"));
  console.log("wrote", name);
}
ws.close(); proc.kill(); process.exit(0);
