#!/bin/sh
exec java -cp "out/$1:$(python3 -c "
import json,re
root='/Users/propensive/work/soundness/out/proscenium/core'
strip=lambda s: re.sub(r'^q?ref:v\d:[0-9a-f]+:','',s)
print(':'.join([strip(x) for x in json.load(open(root+'/compileClasspath.json'))['value']]+[root+'/compile.dest/classes']+[strip(x) for x in json.load(open(root+'/scalaCompilerClasspath.json'))['value']]))")" $2
