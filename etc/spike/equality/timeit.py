import json, subprocess, sys, os, re, time, glob
mod = sys.argv[1]            # e.g. gossamer/test
root = "/Users/propensive/work/soundness/out/" + mod
strip = lambda s: re.sub(r'^q?ref:v\d:[0-9a-f]+:', '', s)
load = lambda n: [strip(x) for x in json.load(open(f"{root}/{n}.json"))["value"]]
compiler = load("scalaCompilerClasspath"); cp = load("compileClasspath")
plugins = []
try: plugins = ["-Xplugin:" + p for p in load("scalacPluginClasspath")]
except Exception as e: pass
srcs = [f for d in load("sources") for f in glob.glob(d + "/**/*.scala", recursive=True)]
opts = load("allScalacOptions") if os.path.exists(root + "/allScalacOptions.json") else load("scalacOptions")
for variant in sys.argv[2:]:
    o = [x for x in opts if not (variant == "off" and x == "-Zbare-equality")]
    out = f"/tmp/eqspike/out/time-{variant}"; subprocess.run(["rm", "-rf", out]); os.makedirs(out)
    t = time.time()
    r = subprocess.run(["java", "-Xss16m", "-Xmx4g", "-cp", ":".join(compiler), "dotty.tools.dotc.Main", "-color:never", "-nowarn",
        "-classpath", ":".join(cp), "-d", out] + plugins + o + srcs, capture_output=True, text=True)
    print(variant, len(srcs), "files", round(time.time() - t, 1), "s", "rc", r.returncode, (r.stdout + r.stderr)[-300:] if r.returncode else "")
