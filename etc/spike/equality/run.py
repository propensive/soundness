import json, subprocess, sys, os, re
root = "/Users/propensive/work/soundness/out/proscenium/core"
strip = lambda s: re.sub(r'^q?ref:v\d:[0-9a-f]+:', '', s)
load = lambda n: [strip(x) for x in json.load(open(f"{root}/{n}.json"))["value"]]
compiler = load("scalaCompilerClasspath")
cp = load("compileClasspath") + [f"{root}/compile.dest/classes"] + [p for p in os.environ.get("EXTRA","").split(":") if p]
opts = [o for o in load("scalacOptions") if not o.startswith("-sourceroot")]
# drop the argument following -sourceroot
raw = load("scalacOptions"); opts = []; skip = False
for o in raw:
    if skip: skip = False; continue
    if o == "-sourceroot": skip = True; continue
    opts.append(o)
extra = ["-Yno-predef", "-Yimports:java.lang,proscenium", "-Ycc-new",
         "-language:experimental.captureChecking", "-language:experimental.separationChecking",
         "-Zbare-equality"]
out = "/tmp/eqspike/out/" + os.path.basename(sys.argv[1]).replace(".scala", "")
os.makedirs(out, exist_ok=True)
cmd = ["java", "-Xss16m", "-cp", ":".join(compiler), "dotty.tools.dotc.Main", "-color:never",
       "-classpath", ":".join(cp), "-d", out] + opts + extra + sys.argv[2:] + [sys.argv[1]]
sys.exit(subprocess.run(cmd).returncode)
