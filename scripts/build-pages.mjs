// Run after the frontend build. Only stage the reviewed demo and its browser assets.
import { createHash } from "node:crypto";
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";

function replaceOnce(html, needle, value) {
  if (html.split(needle).length !== 2)
    throw new Error("Expected one " + needle);
  return html.replace(needle, value);
}

const target = "_site/output/app";
const hash = (data) => createHash("sha256").update(data).digest("hex");
const data = readFileSync("output/app/dashboard_payloads.js");
if (
  hash(data) !==
  "43e6d6c33a94b06d130ab6927748ff2e54a29cd3b61c083f70e6cc52fb3b0d0a"
) {
  throw new Error(
    "Review the public demo data before updating the approved SHA-256.",
  );
}
mkdirSync("_site");
mkdirSync(target + "/assets", { recursive: true });
writeFileSync("_site/index.html", readFileSync("index.html"));
writeFileSync(target + "/dashboard_payloads.js", data);
for (const page of ["index", "technical"]) {
  let html = readFileSync(`frontend/dist/${page}.html`, "utf8");
  for (const ext of ["js", "css"]) {
    const file = `assets/${page}.${ext}`;
    const bytes = readFileSync("frontend/dist/" + file);
    writeFileSync(target + "/" + file, bytes);
    html = replaceOnce(
      html,
      `./${file}"`,
      `./${file}?v=${hash(bytes).slice(0, 12)}"`,
    );
  }
  html = replaceOnce(
    html,
    "./dashboard_payloads.js",
    "./dashboard_payloads.js?v=" + hash(data).slice(0, 12),
  );
  if (page === "index") {
    html = replaceOnce(
      html,
      "<body>",
      `<body>
    <div style="background:#103551;color:white;padding:10px;text-align:center;font:15px system-ui">2026 historical replay · Near-lock public picks · Choose a pool size under Strategy, then Show pool pair</div>`,
    );
  }
  writeFileSync(`${target}/${page}.html`, html);
}
