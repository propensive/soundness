#!/usr/bin/env python3
# Writes lib/gastronomy/src/core/gastronomy.Blake3Lanes.scala: BLAKE3's compression of many
# chunks at once, one chunk to each lane of a Phalanx loop. The mixing is written out in full,
# a `val` for each step, which no one would maintain by hand; run this script after changing it.
#
# Each round is two loops, the four column mixes and the four diagonal ones, since a loop with
# a whole round compiles to a method too large for the JIT to compile, which then runs
# interpreted. The sixteen words of each chunk's state are carried between the loops in sixteen
# arrays, one word of every chunk in each.

import os, sys

def mixes(diagonal):
    out = []
    state = {i: f"s{i}" for i in range(16)}
    count = [0]

    def bind(expression):
        count[0] += 1
        name = f"v{count[0]}"
        out.append(f"val {name} = {expression}")
        return name

    def mix(a, b, c, d, x, y):
        A, B, C, D = state[a], state[b], state[c], state[d]
        A = bind(f"{A} + {B} + w{x}")
        D = bind(f"({D} ^ {A}).rotateRight(16)")
        C = bind(f"{C} + {D}")
        B = bind(f"({B} ^ {C}).rotateRight(12)")
        A = bind(f"{A} + {B} + w{y}")
        D = bind(f"({D} ^ {A}).rotateRight(8)")
        C = bind(f"{C} + {D}")
        B = bind(f"({B} ^ {C}).rotateRight(7)")
        state[a], state[b], state[c], state[d] = A, B, C, D

    if diagonal:
        mix(0, 5, 10, 15, 0, 1); mix(1, 6, 11, 12, 2, 3)
        mix(2, 7, 8, 13, 4, 5); mix(3, 4, 9, 14, 6, 7)
    else:
        mix(0, 4, 8, 12, 0, 1); mix(1, 5, 9, 13, 2, 3)
        mix(2, 6, 10, 14, 4, 5); mix(3, 7, 11, 15, 6, 7)

    for i in range(16): out.append(f"s{i}() = {state[i]}")
    return out

def nest(binders, body, indent):
    lines = [" "*indent + "  "*k + b for k, b in enumerate(binders)]
    inner = " "*indent + "  "*len(binders)
    return lines + [inner + line for line in body]

def parameters(names, indent):
    items = [f"{name}: Array[Int]^" for name in names]
    lines, line = [], ""
    for item in items:
        candidate = (line + ", " + item) if line else item
        if len(" "*indent + "( " + candidate) > 96:
            lines.append(line + ",")
            line = item
        else:
            line = candidate
    lines.append(line)
    first = " "*indent + "( " + lines[0]
    rest = [" "*(indent + 2) + l for l in lines[1:]]
    return [first] + rest

def arguments(names, indent):
    lines, line = [], ""
    for name in names:
        candidate = (line + ", " + name) if line else name
        if len(" "*indent + candidate) > 94:
            lines.append(line + ",")
            line = name
        else:
            line = candidate
    lines.append(line)
    return [" "*indent + l for l in lines]

PERMUTATION = [2, 6, 3, 10, 7, 0, 4, 13, 1, 11, 12, 5, 9, 14, 15, 8]

def schedule(rounds):
    index = list(range(16))
    for _ in range(rounds): index = [index[p] for p in PERMUTATION]
    return index

states = [f"x{i}" for i in range(16)]
values = [f"cv{i}" for i in range(8)]
words = [f"m{j}" for j in range(16)]

def half(name, diagonal, comment):
    lines = [f"  // {comment}"]
    lines.append(f"  def {name}")
    lines += parameters(states + [f"m{j}" for j in range(8)], 4)
    lines[-1] += " )"
    lines.append("  :   Unit =")
    lines.append("")
    binders = [f"x{i}.simd: s{i} =>" for i in range(16)] + [f"m{j}.simd: w{j} =>" for j in range(8)]
    lines += nest(binders, mixes(diagonal), 4)
    lines.append("")
    return lines

def start():
    lines = ["  // The state of each chunk's compression of a block: its chaining value, the first four",
             "  // words of the initialization vector, its counter, the length of a block, and the flags."]
    lines.append("  def start")
    lines += parameters(states + values, 4)
    lines[-1] += ","
    lines.append("      low: Int, high: Int, flags: Int )")
    lines.append("  :   Unit =")
    lines.append("")
    binders = [f"x{i}.simd: s{i} =>" for i in range(16)] + [f"cv{i}.simd: c{i} =>" for i in range(8)]
    body = [f"s{i}() = c{i}" for i in range(8)]
    body += ["s8() = 0x6a09e667", "s9() = 0xbb67ae85", "s10() = 0x3c6ef372", "s11() = 0xa54ff53a"]
    body += ["s12() = s12.index + low", "s13() = high", "s14() = 64", "s15() = flags"]
    lines += nest(binders, body, 4)
    lines.append("")
    return lines

def finish():
    lines = ["  // The chaining value of each chunk after a block: the halves of its state combined."]
    lines.append("  def finish")
    lines += parameters(values + states, 4)
    lines[-1] += " )"
    lines.append("  :   Unit =")
    lines.append("")
    binders = [f"cv{i}.simd: c{i} =>" for i in range(8)] + [f"x{i}.simd: s{i} =>" for i in range(16)]
    lines += nest(binders, [f"c{i}() = s{i} ^ s{i + 8}" for i in range(8)], 4)
    lines.append("")
    return lines

def compress():
    lines = ["  // One block of every chunk compressed into its chaining value: the seven rounds, each with",
             "  // the message words in the order of its row of the schedule."]
    lines.append("  def compress")
    lines += parameters(values + words + states, 4)
    lines[-1] += ","
    lines.append("      low: Int, high: Int, flags: Int )")
    lines.append("  :   Unit =")
    lines.append("")
    lines += arguments(states + values, 6)
    lines.insert(len(lines) - len(arguments(states + values, 6)), "    start")
    # rewrite as a call with arguments in parentheses
    call = ["    start"] + ["      ( " + ", ".join(states[:8]) + ","] + \
           ["        " + ", ".join(states[8:]) + ","] + \
           ["        " + ", ".join(values) + ", low, high, flags )"]
    lines = lines[:lines.index("    start")] + call + [""]
    for r in range(7):
        order = schedule(r)
        first = [f"m{k}" for k in order[:8]]
        second = [f"m{k}" for k in order[8:]]
        lines.append(f"    columns")
        lines.append("      ( " + ", ".join(states[:8]) + ",")
        lines.append("        " + ", ".join(states[8:]) + ",")
        lines.append("        " + ", ".join(first) + " )")
        lines.append("")
        lines.append(f"    diagonals")
        lines.append("      ( " + ", ".join(states[:8]) + ",")
        lines.append("        " + ", ".join(states[8:]) + ",")
        lines.append("        " + ", ".join(second) + " )")
        lines.append("")
    lines.append("    finish")
    lines.append("      ( " + ", ".join(values) + ",")
    lines.append("        " + ", ".join(states[:8]) + ",")
    lines.append("        " + ", ".join(states[8:]) + " )")
    lines.append("")
    return lines


def seed():
    lines = ["  // Every chunk's chaining value, before its first block: the key."]
    lines.append("  def seed")
    lines += parameters(values, 4)
    lines[-1] += ","
    lines.append("      k0: Int, k1: Int, k2: Int, k3: Int, k4: Int, k5: Int, k6: Int, k7: Int )")
    lines.append("  :   Unit =")
    lines.append("")
    binders = [f"cv{i}.simd: c{i} =>" for i in range(8)]
    lines += nest(binders, [f"c{i}() = k{i}" for i in range(8)], 4)
    lines.append("")
    return lines

def transpose():
    lines = [
      "  // The words of block `block` of each of `count` chunks from `offset`, little-endian, as",
      "  // BLAKE3 reads its blocks: word `j` of every chunk into `mj`, one chunk to each lane.",
      "  def transpose",
      "    ( input: Array[Byte]^{caps.any.rd}, offset: Int, count: Int, block: Int,",
    ]
    lines += parameters(words, 6)[0:0]
    params = parameters(words, 4)
    params[0] = "      " + params[0].strip()[2:]
    params = [params[0]] + ["      " + l.strip() for l in params[1:]]
    params[-1] += " )"
    lines += params
    lines += [
      "  :   Unit =",
      "",
      "    Interval.zerary(0, count).each: chunk =>",
      "      val at = offset + 1024*chunk.n0 + 64*block",
      "",
      "      // The caller has checked that `count` whole chunks from `offset` lie in the input, and",
      "      // the furthest word read is the last of a block, so every one lies inside a chunk.",
    ]
    for k in range(8):
        lines.append(f"      val word{k} = input.readWordUnchecked(at + {8*k})")
        lines.append(f"      m{2*k}(chunk.n0) = word{k}.toInt")
        lines.append(f"      m{2*k + 1}(chunk.n0) = (word{k} >>> 32).toInt")
    lines.append("")
    return lines

def chunks():
    lines = [
      "  // The chaining values of `count` whole chunks of `input` from `offset`, the first numbered",
      "  // `counter`, as eight arrays: the first word of every chunk's value, then the second, and so",
      "  // on. The counters of the chunks must not carry into the high word, which the caller ensures.",
      "  def chunks",
      "    ( input: Array[Byte]^{caps.any.rd}, offset: Int, count: Int, key: Array[Int]^{},",
      "      counter: Long, flags: Int )",
      "  :   ( Array[Int]^{}, Array[Int]^{}, Array[Int]^{}, Array[Int]^{}, Array[Int]^{},",
      "        Array[Int]^{}, Array[Int]^{}, Array[Int]^{} ) =",
      "",
    ]
    for name in values + words + states:
        lines.append(f"    val {name}: Array[Int]^ = Array.allocate[Int](count)")
    lines.append("    val low = counter.toInt")
    lines.append("    val high = (counter >>> 32).toInt")
    lines.append("")
    lines.append("    seed")
    lines.append("      ( " + ", ".join(values) + ",")
    keys = [f"key.at(Ordinal.zerary({i})).or(0)" for i in range(8)]
    for pair in range(4):
        end = " )" if pair == 3 else ","
        lines.append("        " + ", ".join(keys[2*pair:2*pair + 2]) + end)
    lines.append("")
    for block in range(16):
        flag = "flags | 1" if block == 0 else "flags | 2" if block == 15 else "flags"
        lines.append("    transpose")
        lines.append(f"      ( input, offset, count, {block},")
        lines.append("        " + ", ".join(words[:8]) + ",")
        lines.append("        " + ", ".join(words[8:]) + " )")
        lines.append("")
        lines.append("    compress")
        lines.append("      ( " + ", ".join(values) + ",")
        lines.append("        " + ", ".join(words[:8]) + ",")
        lines.append("        " + ", ".join(words[8:]) + ",")
        lines.append("        " + ", ".join(states[:8]) + ",")
        lines.append("        " + ", ".join(states[8:]) + ",")
        lines.append(f"        low, high, {flag} )")
        lines.append("")
    lines.append("    ( Array.freeze(cv0), Array.freeze(cv1), Array.freeze(cv2), Array.freeze(cv3),")
    lines.append("      Array.freeze(cv4), Array.freeze(cv5), Array.freeze(cv6), Array.freeze(cv7) )")
    lines.append("")
    return lines

root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
header_source = os.path.join(root, "lib/gastronomy/src/core/gastronomy.Blake3.scala")
header = open(header_source).read().split("package gastronomy")[0]

body = [
  "package gastronomy",
  "",
  "import scala.caps",
  "",
  "import denominative.*",
  "import phalanx.*, simdBackends.adaptiveSimd",
  "import rudiments.*",
  "import vacuous.*",
  "",
  "// Written by `etc/generate-blake3-lanes.py`: change that, and run it, rather than this.",
  "//",
  "// BLAKE3's compression of many chunks at once, as `Blake3.Tuning.Simd` asks: each lane of the",
  "// loops is one chunk, and each array holds one word of every chunk's state, its chaining value",
  "// or its block. A round is two loops, of the column mixes and of the diagonal ones, since a loop",
  "// of a whole round is a method too large for the JIT to compile.",
  "private[gastronomy] object Blake3Lanes:",
]
body += half("columns", False, "The four column mixes of a round, in place in the words of every chunk's state.")
body += half("diagonals", True, "The four diagonal mixes of a round.")
body += start()
body += finish()
body += compress()
body += seed()
body += transpose()
body += chunks()

target = os.path.join(root, "lib/gastronomy/src/core/gastronomy.Blake3Lanes.scala")
open(target, "w").write(header + "\n".join(body).rstrip() + "\n")
print(f"wrote {target}")
