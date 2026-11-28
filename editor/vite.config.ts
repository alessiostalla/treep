import { spawn } from "node:child_process";
import { fileURLToPath } from "node:url";
import { readFile } from "node:fs/promises";
import { defineConfig } from "vite";

const here = (path: string) => fileURLToPath(new URL(path, import.meta.url));

export default defineConfig({
  server: { port: 5175, fs: { allow: [here(".."), here("../../rich-code-editor")] } },
  resolve: { dedupe: ["prosemirror-model", "prosemirror-state", "prosemirror-view", "prosemirror-transform", "prosemirror-commands", "prosemirror-history", "prosemirror-keymap"], alias: {
    "@rich-code/core/chrome.css": here("../../rich-code-editor/packages/core/src/view/chrome.css"),
    "@rich-code/core": here("../../rich-code-editor/packages/core/src/index.ts"),
  } },
  plugins: [{
    name: "treep-bridge",
    configureServer(server) {
      server.middlewares.use("/api/", async (req, res, next) => {
        const route = req.url?.split("?")[0];
        if (!["core", "read", "example"].includes(route?.replace(/^\//, "") ?? "")) return next();
        const core = route === "core" || route === "/core";
        const example = route === "example" || route === "/example";
        if (req.method !== (core || example ? "GET" : "POST")) {
          res.statusCode = 405; res.end(); return;
        }
        res.setHeader("Content-Type", "application/json");
        try {
          let source = "";
          if (example) source = await readFile(here("../examples/build-tree.treep"), "utf8");
          else if (!core) {
            for await (const data of req) {
              source += data.toString();
              if (Buffer.byteLength(source) > 1_000_000) throw new Error("Source exceeds 1 MB");
            }
          }
          const child = spawn(process.env.TREEP_SBCL ?? "sbcl", [
            "--noinform", "--script", here("bridge.lisp"), ...(core ? ["--core"] : []),
          ], { env: { ...process.env, LC_ALL: "en_US.UTF-8", LANG: "en_US.UTF-8" } });
          let output = "", diagnostic = "", done = false;
          const finish = (status: number, body: string) => {
            if (done) return;
            done = true; clearTimeout(timer); res.statusCode = status; res.end(body);
          };
          const timer = setTimeout(() => {
            child.kill(); finish(504, JSON.stringify({ error: "Treep reader timed out" }));
          }, 120_000);
          child.stdout.on("data", data => { output += data; });
          child.stderr.on("data", data => { diagnostic = (diagnostic + data).slice(-12000); });
          child.on("error", error => finish(500, JSON.stringify({ error: error.message })));
          child.on("close", code => {
            try {
              JSON.parse(output);
              finish(code === 0 ? 200 : 422, output);
            } catch {
              finish(500, JSON.stringify({ error: diagnostic || "Treep returned no JSON" }));
            }
          });
          child.stdin.on("error", () => {});
          child.stdin.end(source);
        } catch (error) {
          res.statusCode = 400; res.end(JSON.stringify({ error: String(error) }));
        }
      });
    },
  }],
});
