#!/usr/bin/env node
// PGH · local preview server for the public release (localhost only).
// Serves site/ after the fail-closed disclosure check passes.   node tools/serve_public.mjs [--port 4173]
import http from "node:http";
import fs from "node:fs";
import path from "node:path";
import { readAllowlist, checkTree } from "./check_public.mjs";

const args = process.argv.slice(2);
const pi = args.indexOf("--port");
const port = pi >= 0 ? Number(args[pi + 1]) : 4173;
const ROOT = path.resolve("site");
const r = checkTree("site", readAllowlist("tools/PUBLIC_ALLOWLIST.txt"), { mode: "source", requireCleared: true });
if (r.errors.length) { console.error("Refusing to serve: site/ fails the public check.\n  " + r.errors.join("\n  ")); process.exit(1); }
const TYPES = { ".html": "text/html; charset=utf-8", ".js": "text/javascript; charset=utf-8", ".css": "text/css; charset=utf-8",
  ".json": "application/json; charset=utf-8", ".woff2": "font/woff2", ".png": "image/png" };
http.createServer((req, res) => {
  let file = path.join(ROOT, decodeURIComponent(new URL(req.url, "http://localhost").pathname));
  if (!file.startsWith(ROOT)) { res.writeHead(403); return res.end("forbidden"); }
  if (fs.existsSync(file) && fs.statSync(file).isDirectory()) file = path.join(file, "index.html");
  if (!fs.existsSync(file)) { res.writeHead(404); return res.end("not found"); }
  res.writeHead(200, { "Content-Type": TYPES[path.extname(file)] || "application/octet-stream", "Cache-Control": "no-cache" });
  fs.createReadStream(file).pipe(res);
}).listen(port, "127.0.0.1", () => console.log(`The Price of Getting Home at http://127.0.0.1:${port}/`));
