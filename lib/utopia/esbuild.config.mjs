import fs from "node:fs/promises";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { buildMode, nodeEnv, projectPath } from "./paths.mjs";

process.env.NODE_ENV = nodeEnv;

const [{ default: esbuild }, { default: plugin }] = await Promise.all([
  import("esbuild"),
  import("server-reason-react-esbuild-plugin"),
]);

const configPath = fileURLToPath(import.meta.url);
const runningFromBuildDir = configPath.includes("/_build/default/");
const isProduction = buildMode === "production";

// Derive all paths from the project path
const depth = projectPath ? projectPath.split("/").length : 0;
const utopiaDir = projectPath ? `${projectPath}/_utopia` : "_utopia";
const upSegments = (n) => Array(n).fill("..").join("/");

const nodeModules = runningFromBuildDir
  ? `${upSegments(depth + 2)}/node_modules`
  : depth === 0
    ? "./node_modules"
    : `${upSegments(depth)}/node_modules`;

const sourceBuildRoot = depth === 0
  ? "./_build/default"
  : `${upSegments(depth)}/_build/default`;

// The extractor scans the whole emit target, not only this project's folder:
// client components of libraries (RouterClientRoot) compile into
// target/node_modules.
const melangeRoot = runningFromBuildDir
  ? "_utopia/target"
  : `${sourceBuildRoot}/${utopiaDir}/target`;
const melangeTarget = `${melangeRoot}/${utopiaDir}`;

const clientEntryPath = `${melangeTarget}/client_entry_melange.re.js`;
const devClientPath = `${melangeTarget}/Utopia_dev_client.re.js`;

// Always write to the source tree's _utopia/dist.  When dune runs esbuild
// from _build/default/<project>, the output must NOT land inside the build
// directory — dune cleans up undeclared files there, deleting dist/ when
// other targets in the same subdir are rebuilt.
const sourceProjectRoot = runningFromBuildDir
  ? (projectPath ? `${upSegments(depth + 2)}/${projectPath}` : upSegments(2))
  : ".";
const outdir = `${sourceProjectRoot}/_utopia/dist`;

const bootstrapOutput = `${outdir}/bootstrap.js`;
const browserTargetPrefix = "/target";
const absoluteTargetPrefix = path.join(process.cwd(), melangeRoot).replaceAll("\\", "/");

// In dev mode, include the dev client as a separate entry point
const devClientExists = !isProduction
  ? await fs.access(devClientPath).then(() => true).catch(() => false)
  : false;

const entryPoints = [
  { in: clientEntryPath, out: "client_entry_melange" },
  ...(devClientExists ? [{ in: devClientPath, out: "Utopia_dev_client" }] : []),
];

await esbuild.build({
  entryPoints,
  bundle: true,
  platform: "browser",
  format: "esm",
  splitting: true,
  minify: isProduction,
  outdir,
  define: {
    "process.env.NODE_ENV": JSON.stringify(nodeEnv),
  },
  nodePaths: [nodeModules],
  plugins: [
    plugin({
      target: melangeRoot,
      bootstrapOutput,
      entrypoints: [clientEntryPath],
    }),
  ],
});

const bootstrapContents = await fs.readFile(bootstrapOutput, "utf8");
const rewrittenBootstrap = bootstrapContents
  .replaceAll(absoluteTargetPrefix, browserTargetPrefix)
  .replaceAll(melangeRoot, browserTargetPrefix);

if (rewrittenBootstrap !== bootstrapContents) {
  await fs.writeFile(bootstrapOutput, rewrittenBootstrap, "utf8");
}
