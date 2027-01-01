                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                                                   ╭───╮                                          ┃
┃                                                   │   │                                          ┃
┃                                                   │   │                                          ┃
┃   ╭───────╮╭─────────╮╭───╮ ╭───╮╭───╮╌────╮╭────╌┤   │╭───╮╌────╮╭────────╮╭───────╮╭───────╮   ┃
┃   │   ╭───╯│   ╭─╮   ││   │ │   ││   ╭─╮   ││   ╭─╮   ││   ╭─╮   ││   ╭─╮  ││   ╭───╯│   ╭───╯   ┃
┃   │   ╰───╮│   │ │   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   ╰─╯  ││   ╰───╮│   ╰───╮   ┃
┃   ╰───╮   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   ╭────╯╰───╮   │╰───╮   │   ┃
┃   ╭───╯   ││   ╰─╯   ││   ╰─╯   ││   │ │   ││   ╰─╯   ││   │ │   ││   ╰────╮╭───╯   │╭───╯   │   ┃
┃   ╰───────╯╰─────────╯╰────╌╰───╯╰───╯ ╰───╯╰────╌╰───╯╰───╯ ╰───╯╰────────╯╰───────╯╰───────╯   ┃
┃                                                                                                  ┃
┃    Soundness, version 0.63.0.                                                                    ┃
┃    © Copyright 2021-25 Jon Pretty, Propensive OÜ.                                                ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://soundness.dev/                                                                    ┃
┃                                                                                                  ┃
┃    Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file     ┃
┃    except in compliance with the License. You may obtain a copy of the License at                ┃
┃                                                                                                  ┃
┃        https://www.apache.org/licenses/LICENSE-2.0                                               ┃
┃                                                                                                  ┃
┃    Unless required by applicable law or agreed to in writing,  software distributed under the    ┃
┃    License is distributed on an "AS IS" BASIS,  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,    ┃
┃    either express or implied. See the License for the specific language governing permissions    ┃
┃    and limitations under the License.                                                            ┃
┃                                                                                                  ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package proscenium

// What a `switch` saves against the `match` it replaces: the same cases written both ways,
// over texts, which a `match` already reaches by a search of their hash codes, and over pairs
// of a text and a character, which it tests one after another. The subjects are the cases'
// own constants in a shuffled order, with one in eight which is no case at all.
enum Choice:
  case Switched, Matched

object SwitchData:
  inline val size = 1024
  val plays: Array[String]^{} =
    Array
      ( "Hamlet", "Macbeth", "Othello", "Cymbeline", "Pericles", "Coriolanus",
        "Timon", "Lear", "Troilus", "Titus", "Tempest", "Twelfth",
        "Measure", "Merchant", "Shrew", "Verona", "Windsor", "Winter",
        "Dream", "Ado", "Errors", "Labour", "Antony", "Caesar",
        "Romeo", "Richard", "Henry", "Juliet", "Kinsmen", "Cardenio",
        "Edward", "Thomas" )

  private def shuffled(count: Int): Array[Int]^{} =
    val random = new java.util.Random(2718281828L)
    Array.tabulate(size) { index => if random.nextInt(8) == 0 then -1 else random.nextInt(count) }

  // A fresh string for each subject, equal to a case's constant and never the constant itself,
  // so that a comparison of references settles nothing.
  private def texts(count: Int): Array[String]^{} =
    val chosen = shuffled(count)

    Array.tabulate(size): index =>
      if chosen(index) < 0 then new String("Arden"+index) else new String(plays(chosen(index)))

  private def pairs(count: Int): Array[(String, Char)]^{} =
    val chosen = shuffled(count)
    val acts = "ivxl"

    Array.tabulate(size): index =>
      if chosen(index) < 0 then (new String("Arden"), 'c')
      else (new String(plays(chosen(index)/4)), Primitive.charAt(acts, chosen(index)%4))

  val texts8: Array[String]^{} = texts(8)
  val texts32: Array[String]^{} = texts(32)
  val pairs8: Array[(String, Char)]^{} = pairs(8)
  val pairs32: Array[(String, Char)]^{} = pairs(32)

  def text8Switched(subject: String): Int = subject.switch:
    case "Hamlet" => 1
    case "Macbeth" => 2
    case "Othello" => 3
    case "Cymbeline" => 4
    case "Pericles" => 5
    case "Coriolanus" => 6
    case "Timon" => 7
    case "Lear" => 8
    case _ => 0

  def text8Matched(subject: String): Int = subject match
    case "Hamlet" => 1
    case "Macbeth" => 2
    case "Othello" => 3
    case "Cymbeline" => 4
    case "Pericles" => 5
    case "Coriolanus" => 6
    case "Timon" => 7
    case "Lear" => 8
    case _ => 0

  def pair8Switched(subject: (String, Char)): Int = subject.switch:
    case ("Hamlet", 'i') => 1
    case ("Hamlet", 'v') => 2
    case ("Hamlet", 'x') => 3
    case ("Hamlet", 'l') => 4
    case ("Macbeth", 'i') => 5
    case ("Macbeth", 'v') => 6
    case ("Macbeth", 'x') => 7
    case ("Macbeth", 'l') => 8
    case _ => 0

  def pair8Matched(subject: (String, Char)): Int = subject match
    case ("Hamlet", 'i') => 1
    case ("Hamlet", 'v') => 2
    case ("Hamlet", 'x') => 3
    case ("Hamlet", 'l') => 4
    case ("Macbeth", 'i') => 5
    case ("Macbeth", 'v') => 6
    case ("Macbeth", 'x') => 7
    case ("Macbeth", 'l') => 8
    case _ => 0

  def text32Switched(subject: String): Int = subject.switch:
    case "Hamlet" => 1
    case "Macbeth" => 2
    case "Othello" => 3
    case "Cymbeline" => 4
    case "Pericles" => 5
    case "Coriolanus" => 6
    case "Timon" => 7
    case "Lear" => 8
    case "Troilus" => 9
    case "Titus" => 10
    case "Tempest" => 11
    case "Twelfth" => 12
    case "Measure" => 13
    case "Merchant" => 14
    case "Shrew" => 15
    case "Verona" => 16
    case "Windsor" => 17
    case "Winter" => 18
    case "Dream" => 19
    case "Ado" => 20
    case "Errors" => 21
    case "Labour" => 22
    case "Antony" => 23
    case "Caesar" => 24
    case "Romeo" => 25
    case "Richard" => 26
    case "Henry" => 27
    case "Juliet" => 28
    case "Kinsmen" => 29
    case "Cardenio" => 30
    case "Edward" => 31
    case "Thomas" => 32
    case _ => 0

  def text32Matched(subject: String): Int = subject match
    case "Hamlet" => 1
    case "Macbeth" => 2
    case "Othello" => 3
    case "Cymbeline" => 4
    case "Pericles" => 5
    case "Coriolanus" => 6
    case "Timon" => 7
    case "Lear" => 8
    case "Troilus" => 9
    case "Titus" => 10
    case "Tempest" => 11
    case "Twelfth" => 12
    case "Measure" => 13
    case "Merchant" => 14
    case "Shrew" => 15
    case "Verona" => 16
    case "Windsor" => 17
    case "Winter" => 18
    case "Dream" => 19
    case "Ado" => 20
    case "Errors" => 21
    case "Labour" => 22
    case "Antony" => 23
    case "Caesar" => 24
    case "Romeo" => 25
    case "Richard" => 26
    case "Henry" => 27
    case "Juliet" => 28
    case "Kinsmen" => 29
    case "Cardenio" => 30
    case "Edward" => 31
    case "Thomas" => 32
    case _ => 0

  def pair32Switched(subject: (String, Char)): Int = subject.switch:
    case ("Hamlet", 'i') => 1
    case ("Hamlet", 'v') => 2
    case ("Hamlet", 'x') => 3
    case ("Hamlet", 'l') => 4
    case ("Macbeth", 'i') => 5
    case ("Macbeth", 'v') => 6
    case ("Macbeth", 'x') => 7
    case ("Macbeth", 'l') => 8
    case ("Othello", 'i') => 9
    case ("Othello", 'v') => 10
    case ("Othello", 'x') => 11
    case ("Othello", 'l') => 12
    case ("Cymbeline", 'i') => 13
    case ("Cymbeline", 'v') => 14
    case ("Cymbeline", 'x') => 15
    case ("Cymbeline", 'l') => 16
    case ("Pericles", 'i') => 17
    case ("Pericles", 'v') => 18
    case ("Pericles", 'x') => 19
    case ("Pericles", 'l') => 20
    case ("Coriolanus", 'i') => 21
    case ("Coriolanus", 'v') => 22
    case ("Coriolanus", 'x') => 23
    case ("Coriolanus", 'l') => 24
    case ("Timon", 'i') => 25
    case ("Timon", 'v') => 26
    case ("Timon", 'x') => 27
    case ("Timon", 'l') => 28
    case ("Lear", 'i') => 29
    case ("Lear", 'v') => 30
    case ("Lear", 'x') => 31
    case ("Lear", 'l') => 32
    case _ => 0

  def pair32Matched(subject: (String, Char)): Int = subject match
    case ("Hamlet", 'i') => 1
    case ("Hamlet", 'v') => 2
    case ("Hamlet", 'x') => 3
    case ("Hamlet", 'l') => 4
    case ("Macbeth", 'i') => 5
    case ("Macbeth", 'v') => 6
    case ("Macbeth", 'x') => 7
    case ("Macbeth", 'l') => 8
    case ("Othello", 'i') => 9
    case ("Othello", 'v') => 10
    case ("Othello", 'x') => 11
    case ("Othello", 'l') => 12
    case ("Cymbeline", 'i') => 13
    case ("Cymbeline", 'v') => 14
    case ("Cymbeline", 'x') => 15
    case ("Cymbeline", 'l') => 16
    case ("Pericles", 'i') => 17
    case ("Pericles", 'v') => 18
    case ("Pericles", 'x') => 19
    case ("Pericles", 'l') => 20
    case ("Coriolanus", 'i') => 21
    case ("Coriolanus", 'v') => 22
    case ("Coriolanus", 'x') => 23
    case ("Coriolanus", 'l') => 24
    case ("Timon", 'i') => 25
    case ("Timon", 'v') => 26
    case ("Timon", 'x') => 27
    case ("Timon", 'l') => 28
    case ("Lear", 'i') => 29
    case ("Lear", 'v') => 30
    case ("Lear", 'x') => 31
    case ("Lear", 'l') => 32
    case _ => 0

  def texts8Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += text8Switched(texts8(index)) }
    sum

  def texts8Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += text8Matched(texts8(index)) }
    sum

  def texts32Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += text32Switched(texts32(index)) }
    sum

  def texts32Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += text32Matched(texts32(index)) }
    sum

  def pairs8Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += pair8Switched(pairs8(index)) }
    sum

  def pairs8Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += pair8Matched(pairs8(index)) }
    sum

  def pairs32Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += pair32Switched(pairs32(index)) }
    sum

  def pairs32Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += pair32Matched(pairs32(index)) }
    sum

  // Harder subjects for a `match`: texts of one length with a common beginning, so that a
  // comparison which fails has read most of both; pairs whose first parts are all different,
  // so that no test serves two cases; and pairs of integers.
  val sonnets: Array[String]^{} = Array.tabulate(128) { index => "sonnet-"+(100 + index) }

  private def sonnetTexts(count: Int): Array[String]^{} =
    val chosen = shuffled(count)

    Array.tabulate(size): index =>
      if chosen(index) < 0 then new String("sonnet-"+(900 + index%100))
      else new String(sonnets(chosen(index)))

  private def sonnetPairs(count: Int): Array[(String, Char)]^{} =
    val chosen = shuffled(count)
    val acts = "ivxl"

    Array.tabulate(size): index =>
      if chosen(index) < 0 then (new String("sonnet-"+(900 + index%100)), 'c')
      else (new String(sonnets(chosen(index))), Primitive.charAt(acts, chosen(index)%4))

  private def numberPairs(count: Int): Array[(Int, Int)]^{} =
    val chosen = shuffled(count)

    Array.tabulate(size): index =>
      if chosen(index) < 0 then (-1, index)
      else ((chosen(index)*7919 + 13)%1009, (chosen(index)*104729 + 7)%997)

  val sonnets128: Array[String]^{} = sonnetTexts(128)
  val lines32: Array[(String, Char)]^{} = sonnetPairs(32)
  val lines128: Array[(String, Char)]^{} = sonnetPairs(128)
  val numbers32: Array[(Int, Int)]^{} = numberPairs(32)
  val numbers128: Array[(Int, Int)]^{} = numberPairs(128)

  def sonnet128Switched(subject: String): Int = subject.switch:
    case "sonnet-100" => 1
    case "sonnet-101" => 2
    case "sonnet-102" => 3
    case "sonnet-103" => 4
    case "sonnet-104" => 5
    case "sonnet-105" => 6
    case "sonnet-106" => 7
    case "sonnet-107" => 8
    case "sonnet-108" => 9
    case "sonnet-109" => 10
    case "sonnet-110" => 11
    case "sonnet-111" => 12
    case "sonnet-112" => 13
    case "sonnet-113" => 14
    case "sonnet-114" => 15
    case "sonnet-115" => 16
    case "sonnet-116" => 17
    case "sonnet-117" => 18
    case "sonnet-118" => 19
    case "sonnet-119" => 20
    case "sonnet-120" => 21
    case "sonnet-121" => 22
    case "sonnet-122" => 23
    case "sonnet-123" => 24
    case "sonnet-124" => 25
    case "sonnet-125" => 26
    case "sonnet-126" => 27
    case "sonnet-127" => 28
    case "sonnet-128" => 29
    case "sonnet-129" => 30
    case "sonnet-130" => 31
    case "sonnet-131" => 32
    case "sonnet-132" => 33
    case "sonnet-133" => 34
    case "sonnet-134" => 35
    case "sonnet-135" => 36
    case "sonnet-136" => 37
    case "sonnet-137" => 38
    case "sonnet-138" => 39
    case "sonnet-139" => 40
    case "sonnet-140" => 41
    case "sonnet-141" => 42
    case "sonnet-142" => 43
    case "sonnet-143" => 44
    case "sonnet-144" => 45
    case "sonnet-145" => 46
    case "sonnet-146" => 47
    case "sonnet-147" => 48
    case "sonnet-148" => 49
    case "sonnet-149" => 50
    case "sonnet-150" => 51
    case "sonnet-151" => 52
    case "sonnet-152" => 53
    case "sonnet-153" => 54
    case "sonnet-154" => 55
    case "sonnet-155" => 56
    case "sonnet-156" => 57
    case "sonnet-157" => 58
    case "sonnet-158" => 59
    case "sonnet-159" => 60
    case "sonnet-160" => 61
    case "sonnet-161" => 62
    case "sonnet-162" => 63
    case "sonnet-163" => 64
    case "sonnet-164" => 65
    case "sonnet-165" => 66
    case "sonnet-166" => 67
    case "sonnet-167" => 68
    case "sonnet-168" => 69
    case "sonnet-169" => 70
    case "sonnet-170" => 71
    case "sonnet-171" => 72
    case "sonnet-172" => 73
    case "sonnet-173" => 74
    case "sonnet-174" => 75
    case "sonnet-175" => 76
    case "sonnet-176" => 77
    case "sonnet-177" => 78
    case "sonnet-178" => 79
    case "sonnet-179" => 80
    case "sonnet-180" => 81
    case "sonnet-181" => 82
    case "sonnet-182" => 83
    case "sonnet-183" => 84
    case "sonnet-184" => 85
    case "sonnet-185" => 86
    case "sonnet-186" => 87
    case "sonnet-187" => 88
    case "sonnet-188" => 89
    case "sonnet-189" => 90
    case "sonnet-190" => 91
    case "sonnet-191" => 92
    case "sonnet-192" => 93
    case "sonnet-193" => 94
    case "sonnet-194" => 95
    case "sonnet-195" => 96
    case "sonnet-196" => 97
    case "sonnet-197" => 98
    case "sonnet-198" => 99
    case "sonnet-199" => 100
    case "sonnet-200" => 101
    case "sonnet-201" => 102
    case "sonnet-202" => 103
    case "sonnet-203" => 104
    case "sonnet-204" => 105
    case "sonnet-205" => 106
    case "sonnet-206" => 107
    case "sonnet-207" => 108
    case "sonnet-208" => 109
    case "sonnet-209" => 110
    case "sonnet-210" => 111
    case "sonnet-211" => 112
    case "sonnet-212" => 113
    case "sonnet-213" => 114
    case "sonnet-214" => 115
    case "sonnet-215" => 116
    case "sonnet-216" => 117
    case "sonnet-217" => 118
    case "sonnet-218" => 119
    case "sonnet-219" => 120
    case "sonnet-220" => 121
    case "sonnet-221" => 122
    case "sonnet-222" => 123
    case "sonnet-223" => 124
    case "sonnet-224" => 125
    case "sonnet-225" => 126
    case "sonnet-226" => 127
    case "sonnet-227" => 128
    case _ => 0

  def sonnet128Matched(subject: String): Int = subject match
    case "sonnet-100" => 1
    case "sonnet-101" => 2
    case "sonnet-102" => 3
    case "sonnet-103" => 4
    case "sonnet-104" => 5
    case "sonnet-105" => 6
    case "sonnet-106" => 7
    case "sonnet-107" => 8
    case "sonnet-108" => 9
    case "sonnet-109" => 10
    case "sonnet-110" => 11
    case "sonnet-111" => 12
    case "sonnet-112" => 13
    case "sonnet-113" => 14
    case "sonnet-114" => 15
    case "sonnet-115" => 16
    case "sonnet-116" => 17
    case "sonnet-117" => 18
    case "sonnet-118" => 19
    case "sonnet-119" => 20
    case "sonnet-120" => 21
    case "sonnet-121" => 22
    case "sonnet-122" => 23
    case "sonnet-123" => 24
    case "sonnet-124" => 25
    case "sonnet-125" => 26
    case "sonnet-126" => 27
    case "sonnet-127" => 28
    case "sonnet-128" => 29
    case "sonnet-129" => 30
    case "sonnet-130" => 31
    case "sonnet-131" => 32
    case "sonnet-132" => 33
    case "sonnet-133" => 34
    case "sonnet-134" => 35
    case "sonnet-135" => 36
    case "sonnet-136" => 37
    case "sonnet-137" => 38
    case "sonnet-138" => 39
    case "sonnet-139" => 40
    case "sonnet-140" => 41
    case "sonnet-141" => 42
    case "sonnet-142" => 43
    case "sonnet-143" => 44
    case "sonnet-144" => 45
    case "sonnet-145" => 46
    case "sonnet-146" => 47
    case "sonnet-147" => 48
    case "sonnet-148" => 49
    case "sonnet-149" => 50
    case "sonnet-150" => 51
    case "sonnet-151" => 52
    case "sonnet-152" => 53
    case "sonnet-153" => 54
    case "sonnet-154" => 55
    case "sonnet-155" => 56
    case "sonnet-156" => 57
    case "sonnet-157" => 58
    case "sonnet-158" => 59
    case "sonnet-159" => 60
    case "sonnet-160" => 61
    case "sonnet-161" => 62
    case "sonnet-162" => 63
    case "sonnet-163" => 64
    case "sonnet-164" => 65
    case "sonnet-165" => 66
    case "sonnet-166" => 67
    case "sonnet-167" => 68
    case "sonnet-168" => 69
    case "sonnet-169" => 70
    case "sonnet-170" => 71
    case "sonnet-171" => 72
    case "sonnet-172" => 73
    case "sonnet-173" => 74
    case "sonnet-174" => 75
    case "sonnet-175" => 76
    case "sonnet-176" => 77
    case "sonnet-177" => 78
    case "sonnet-178" => 79
    case "sonnet-179" => 80
    case "sonnet-180" => 81
    case "sonnet-181" => 82
    case "sonnet-182" => 83
    case "sonnet-183" => 84
    case "sonnet-184" => 85
    case "sonnet-185" => 86
    case "sonnet-186" => 87
    case "sonnet-187" => 88
    case "sonnet-188" => 89
    case "sonnet-189" => 90
    case "sonnet-190" => 91
    case "sonnet-191" => 92
    case "sonnet-192" => 93
    case "sonnet-193" => 94
    case "sonnet-194" => 95
    case "sonnet-195" => 96
    case "sonnet-196" => 97
    case "sonnet-197" => 98
    case "sonnet-198" => 99
    case "sonnet-199" => 100
    case "sonnet-200" => 101
    case "sonnet-201" => 102
    case "sonnet-202" => 103
    case "sonnet-203" => 104
    case "sonnet-204" => 105
    case "sonnet-205" => 106
    case "sonnet-206" => 107
    case "sonnet-207" => 108
    case "sonnet-208" => 109
    case "sonnet-209" => 110
    case "sonnet-210" => 111
    case "sonnet-211" => 112
    case "sonnet-212" => 113
    case "sonnet-213" => 114
    case "sonnet-214" => 115
    case "sonnet-215" => 116
    case "sonnet-216" => 117
    case "sonnet-217" => 118
    case "sonnet-218" => 119
    case "sonnet-219" => 120
    case "sonnet-220" => 121
    case "sonnet-221" => 122
    case "sonnet-222" => 123
    case "sonnet-223" => 124
    case "sonnet-224" => 125
    case "sonnet-225" => 126
    case "sonnet-226" => 127
    case "sonnet-227" => 128
    case _ => 0

  def sonnets128Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += sonnet128Switched(sonnets128(index)) }
    sum

  def sonnets128Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += sonnet128Matched(sonnets128(index)) }
    sum

  def line32Switched(subject: (String, Char)): Int = subject.switch:
    case ("sonnet-100", 'i') => 1
    case ("sonnet-101", 'v') => 2
    case ("sonnet-102", 'x') => 3
    case ("sonnet-103", 'l') => 4
    case ("sonnet-104", 'i') => 5
    case ("sonnet-105", 'v') => 6
    case ("sonnet-106", 'x') => 7
    case ("sonnet-107", 'l') => 8
    case ("sonnet-108", 'i') => 9
    case ("sonnet-109", 'v') => 10
    case ("sonnet-110", 'x') => 11
    case ("sonnet-111", 'l') => 12
    case ("sonnet-112", 'i') => 13
    case ("sonnet-113", 'v') => 14
    case ("sonnet-114", 'x') => 15
    case ("sonnet-115", 'l') => 16
    case ("sonnet-116", 'i') => 17
    case ("sonnet-117", 'v') => 18
    case ("sonnet-118", 'x') => 19
    case ("sonnet-119", 'l') => 20
    case ("sonnet-120", 'i') => 21
    case ("sonnet-121", 'v') => 22
    case ("sonnet-122", 'x') => 23
    case ("sonnet-123", 'l') => 24
    case ("sonnet-124", 'i') => 25
    case ("sonnet-125", 'v') => 26
    case ("sonnet-126", 'x') => 27
    case ("sonnet-127", 'l') => 28
    case ("sonnet-128", 'i') => 29
    case ("sonnet-129", 'v') => 30
    case ("sonnet-130", 'x') => 31
    case ("sonnet-131", 'l') => 32
    case _ => 0

  def line32Matched(subject: (String, Char)): Int = subject match
    case ("sonnet-100", 'i') => 1
    case ("sonnet-101", 'v') => 2
    case ("sonnet-102", 'x') => 3
    case ("sonnet-103", 'l') => 4
    case ("sonnet-104", 'i') => 5
    case ("sonnet-105", 'v') => 6
    case ("sonnet-106", 'x') => 7
    case ("sonnet-107", 'l') => 8
    case ("sonnet-108", 'i') => 9
    case ("sonnet-109", 'v') => 10
    case ("sonnet-110", 'x') => 11
    case ("sonnet-111", 'l') => 12
    case ("sonnet-112", 'i') => 13
    case ("sonnet-113", 'v') => 14
    case ("sonnet-114", 'x') => 15
    case ("sonnet-115", 'l') => 16
    case ("sonnet-116", 'i') => 17
    case ("sonnet-117", 'v') => 18
    case ("sonnet-118", 'x') => 19
    case ("sonnet-119", 'l') => 20
    case ("sonnet-120", 'i') => 21
    case ("sonnet-121", 'v') => 22
    case ("sonnet-122", 'x') => 23
    case ("sonnet-123", 'l') => 24
    case ("sonnet-124", 'i') => 25
    case ("sonnet-125", 'v') => 26
    case ("sonnet-126", 'x') => 27
    case ("sonnet-127", 'l') => 28
    case ("sonnet-128", 'i') => 29
    case ("sonnet-129", 'v') => 30
    case ("sonnet-130", 'x') => 31
    case ("sonnet-131", 'l') => 32
    case _ => 0

  def lines32Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += line32Switched(lines32(index)) }
    sum

  def lines32Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += line32Matched(lines32(index)) }
    sum

  def line128Switched(subject: (String, Char)): Int = subject.switch:
    case ("sonnet-100", 'i') => 1
    case ("sonnet-101", 'v') => 2
    case ("sonnet-102", 'x') => 3
    case ("sonnet-103", 'l') => 4
    case ("sonnet-104", 'i') => 5
    case ("sonnet-105", 'v') => 6
    case ("sonnet-106", 'x') => 7
    case ("sonnet-107", 'l') => 8
    case ("sonnet-108", 'i') => 9
    case ("sonnet-109", 'v') => 10
    case ("sonnet-110", 'x') => 11
    case ("sonnet-111", 'l') => 12
    case ("sonnet-112", 'i') => 13
    case ("sonnet-113", 'v') => 14
    case ("sonnet-114", 'x') => 15
    case ("sonnet-115", 'l') => 16
    case ("sonnet-116", 'i') => 17
    case ("sonnet-117", 'v') => 18
    case ("sonnet-118", 'x') => 19
    case ("sonnet-119", 'l') => 20
    case ("sonnet-120", 'i') => 21
    case ("sonnet-121", 'v') => 22
    case ("sonnet-122", 'x') => 23
    case ("sonnet-123", 'l') => 24
    case ("sonnet-124", 'i') => 25
    case ("sonnet-125", 'v') => 26
    case ("sonnet-126", 'x') => 27
    case ("sonnet-127", 'l') => 28
    case ("sonnet-128", 'i') => 29
    case ("sonnet-129", 'v') => 30
    case ("sonnet-130", 'x') => 31
    case ("sonnet-131", 'l') => 32
    case ("sonnet-132", 'i') => 33
    case ("sonnet-133", 'v') => 34
    case ("sonnet-134", 'x') => 35
    case ("sonnet-135", 'l') => 36
    case ("sonnet-136", 'i') => 37
    case ("sonnet-137", 'v') => 38
    case ("sonnet-138", 'x') => 39
    case ("sonnet-139", 'l') => 40
    case ("sonnet-140", 'i') => 41
    case ("sonnet-141", 'v') => 42
    case ("sonnet-142", 'x') => 43
    case ("sonnet-143", 'l') => 44
    case ("sonnet-144", 'i') => 45
    case ("sonnet-145", 'v') => 46
    case ("sonnet-146", 'x') => 47
    case ("sonnet-147", 'l') => 48
    case ("sonnet-148", 'i') => 49
    case ("sonnet-149", 'v') => 50
    case ("sonnet-150", 'x') => 51
    case ("sonnet-151", 'l') => 52
    case ("sonnet-152", 'i') => 53
    case ("sonnet-153", 'v') => 54
    case ("sonnet-154", 'x') => 55
    case ("sonnet-155", 'l') => 56
    case ("sonnet-156", 'i') => 57
    case ("sonnet-157", 'v') => 58
    case ("sonnet-158", 'x') => 59
    case ("sonnet-159", 'l') => 60
    case ("sonnet-160", 'i') => 61
    case ("sonnet-161", 'v') => 62
    case ("sonnet-162", 'x') => 63
    case ("sonnet-163", 'l') => 64
    case ("sonnet-164", 'i') => 65
    case ("sonnet-165", 'v') => 66
    case ("sonnet-166", 'x') => 67
    case ("sonnet-167", 'l') => 68
    case ("sonnet-168", 'i') => 69
    case ("sonnet-169", 'v') => 70
    case ("sonnet-170", 'x') => 71
    case ("sonnet-171", 'l') => 72
    case ("sonnet-172", 'i') => 73
    case ("sonnet-173", 'v') => 74
    case ("sonnet-174", 'x') => 75
    case ("sonnet-175", 'l') => 76
    case ("sonnet-176", 'i') => 77
    case ("sonnet-177", 'v') => 78
    case ("sonnet-178", 'x') => 79
    case ("sonnet-179", 'l') => 80
    case ("sonnet-180", 'i') => 81
    case ("sonnet-181", 'v') => 82
    case ("sonnet-182", 'x') => 83
    case ("sonnet-183", 'l') => 84
    case ("sonnet-184", 'i') => 85
    case ("sonnet-185", 'v') => 86
    case ("sonnet-186", 'x') => 87
    case ("sonnet-187", 'l') => 88
    case ("sonnet-188", 'i') => 89
    case ("sonnet-189", 'v') => 90
    case ("sonnet-190", 'x') => 91
    case ("sonnet-191", 'l') => 92
    case ("sonnet-192", 'i') => 93
    case ("sonnet-193", 'v') => 94
    case ("sonnet-194", 'x') => 95
    case ("sonnet-195", 'l') => 96
    case ("sonnet-196", 'i') => 97
    case ("sonnet-197", 'v') => 98
    case ("sonnet-198", 'x') => 99
    case ("sonnet-199", 'l') => 100
    case ("sonnet-200", 'i') => 101
    case ("sonnet-201", 'v') => 102
    case ("sonnet-202", 'x') => 103
    case ("sonnet-203", 'l') => 104
    case ("sonnet-204", 'i') => 105
    case ("sonnet-205", 'v') => 106
    case ("sonnet-206", 'x') => 107
    case ("sonnet-207", 'l') => 108
    case ("sonnet-208", 'i') => 109
    case ("sonnet-209", 'v') => 110
    case ("sonnet-210", 'x') => 111
    case ("sonnet-211", 'l') => 112
    case ("sonnet-212", 'i') => 113
    case ("sonnet-213", 'v') => 114
    case ("sonnet-214", 'x') => 115
    case ("sonnet-215", 'l') => 116
    case ("sonnet-216", 'i') => 117
    case ("sonnet-217", 'v') => 118
    case ("sonnet-218", 'x') => 119
    case ("sonnet-219", 'l') => 120
    case ("sonnet-220", 'i') => 121
    case ("sonnet-221", 'v') => 122
    case ("sonnet-222", 'x') => 123
    case ("sonnet-223", 'l') => 124
    case ("sonnet-224", 'i') => 125
    case ("sonnet-225", 'v') => 126
    case ("sonnet-226", 'x') => 127
    case ("sonnet-227", 'l') => 128
    case _ => 0

  def line128Matched(subject: (String, Char)): Int = subject match
    case ("sonnet-100", 'i') => 1
    case ("sonnet-101", 'v') => 2
    case ("sonnet-102", 'x') => 3
    case ("sonnet-103", 'l') => 4
    case ("sonnet-104", 'i') => 5
    case ("sonnet-105", 'v') => 6
    case ("sonnet-106", 'x') => 7
    case ("sonnet-107", 'l') => 8
    case ("sonnet-108", 'i') => 9
    case ("sonnet-109", 'v') => 10
    case ("sonnet-110", 'x') => 11
    case ("sonnet-111", 'l') => 12
    case ("sonnet-112", 'i') => 13
    case ("sonnet-113", 'v') => 14
    case ("sonnet-114", 'x') => 15
    case ("sonnet-115", 'l') => 16
    case ("sonnet-116", 'i') => 17
    case ("sonnet-117", 'v') => 18
    case ("sonnet-118", 'x') => 19
    case ("sonnet-119", 'l') => 20
    case ("sonnet-120", 'i') => 21
    case ("sonnet-121", 'v') => 22
    case ("sonnet-122", 'x') => 23
    case ("sonnet-123", 'l') => 24
    case ("sonnet-124", 'i') => 25
    case ("sonnet-125", 'v') => 26
    case ("sonnet-126", 'x') => 27
    case ("sonnet-127", 'l') => 28
    case ("sonnet-128", 'i') => 29
    case ("sonnet-129", 'v') => 30
    case ("sonnet-130", 'x') => 31
    case ("sonnet-131", 'l') => 32
    case ("sonnet-132", 'i') => 33
    case ("sonnet-133", 'v') => 34
    case ("sonnet-134", 'x') => 35
    case ("sonnet-135", 'l') => 36
    case ("sonnet-136", 'i') => 37
    case ("sonnet-137", 'v') => 38
    case ("sonnet-138", 'x') => 39
    case ("sonnet-139", 'l') => 40
    case ("sonnet-140", 'i') => 41
    case ("sonnet-141", 'v') => 42
    case ("sonnet-142", 'x') => 43
    case ("sonnet-143", 'l') => 44
    case ("sonnet-144", 'i') => 45
    case ("sonnet-145", 'v') => 46
    case ("sonnet-146", 'x') => 47
    case ("sonnet-147", 'l') => 48
    case ("sonnet-148", 'i') => 49
    case ("sonnet-149", 'v') => 50
    case ("sonnet-150", 'x') => 51
    case ("sonnet-151", 'l') => 52
    case ("sonnet-152", 'i') => 53
    case ("sonnet-153", 'v') => 54
    case ("sonnet-154", 'x') => 55
    case ("sonnet-155", 'l') => 56
    case ("sonnet-156", 'i') => 57
    case ("sonnet-157", 'v') => 58
    case ("sonnet-158", 'x') => 59
    case ("sonnet-159", 'l') => 60
    case ("sonnet-160", 'i') => 61
    case ("sonnet-161", 'v') => 62
    case ("sonnet-162", 'x') => 63
    case ("sonnet-163", 'l') => 64
    case ("sonnet-164", 'i') => 65
    case ("sonnet-165", 'v') => 66
    case ("sonnet-166", 'x') => 67
    case ("sonnet-167", 'l') => 68
    case ("sonnet-168", 'i') => 69
    case ("sonnet-169", 'v') => 70
    case ("sonnet-170", 'x') => 71
    case ("sonnet-171", 'l') => 72
    case ("sonnet-172", 'i') => 73
    case ("sonnet-173", 'v') => 74
    case ("sonnet-174", 'x') => 75
    case ("sonnet-175", 'l') => 76
    case ("sonnet-176", 'i') => 77
    case ("sonnet-177", 'v') => 78
    case ("sonnet-178", 'x') => 79
    case ("sonnet-179", 'l') => 80
    case ("sonnet-180", 'i') => 81
    case ("sonnet-181", 'v') => 82
    case ("sonnet-182", 'x') => 83
    case ("sonnet-183", 'l') => 84
    case ("sonnet-184", 'i') => 85
    case ("sonnet-185", 'v') => 86
    case ("sonnet-186", 'x') => 87
    case ("sonnet-187", 'l') => 88
    case ("sonnet-188", 'i') => 89
    case ("sonnet-189", 'v') => 90
    case ("sonnet-190", 'x') => 91
    case ("sonnet-191", 'l') => 92
    case ("sonnet-192", 'i') => 93
    case ("sonnet-193", 'v') => 94
    case ("sonnet-194", 'x') => 95
    case ("sonnet-195", 'l') => 96
    case ("sonnet-196", 'i') => 97
    case ("sonnet-197", 'v') => 98
    case ("sonnet-198", 'x') => 99
    case ("sonnet-199", 'l') => 100
    case ("sonnet-200", 'i') => 101
    case ("sonnet-201", 'v') => 102
    case ("sonnet-202", 'x') => 103
    case ("sonnet-203", 'l') => 104
    case ("sonnet-204", 'i') => 105
    case ("sonnet-205", 'v') => 106
    case ("sonnet-206", 'x') => 107
    case ("sonnet-207", 'l') => 108
    case ("sonnet-208", 'i') => 109
    case ("sonnet-209", 'v') => 110
    case ("sonnet-210", 'x') => 111
    case ("sonnet-211", 'l') => 112
    case ("sonnet-212", 'i') => 113
    case ("sonnet-213", 'v') => 114
    case ("sonnet-214", 'x') => 115
    case ("sonnet-215", 'l') => 116
    case ("sonnet-216", 'i') => 117
    case ("sonnet-217", 'v') => 118
    case ("sonnet-218", 'x') => 119
    case ("sonnet-219", 'l') => 120
    case ("sonnet-220", 'i') => 121
    case ("sonnet-221", 'v') => 122
    case ("sonnet-222", 'x') => 123
    case ("sonnet-223", 'l') => 124
    case ("sonnet-224", 'i') => 125
    case ("sonnet-225", 'v') => 126
    case ("sonnet-226", 'x') => 127
    case ("sonnet-227", 'l') => 128
    case _ => 0

  def lines128Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += line128Switched(lines128(index)) }
    sum

  def lines128Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += line128Matched(lines128(index)) }
    sum

  def number32Switched(subject: (Int, Int)): Int = subject.switch:
    case (13, 7) => 1
    case (869, 51) => 2
    case (716, 95) => 3
    case (563, 139) => 4
    case (410, 183) => 5
    case (257, 227) => 6
    case (104, 271) => 7
    case (960, 315) => 8
    case (807, 359) => 9
    case (654, 403) => 10
    case (501, 447) => 11
    case (348, 491) => 12
    case (195, 535) => 13
    case (42, 579) => 14
    case (898, 623) => 15
    case (745, 667) => 16
    case (592, 711) => 17
    case (439, 755) => 18
    case (286, 799) => 19
    case (133, 843) => 20
    case (989, 887) => 21
    case (836, 931) => 22
    case (683, 975) => 23
    case (530, 22) => 24
    case (377, 66) => 25
    case (224, 110) => 26
    case (71, 154) => 27
    case (927, 198) => 28
    case (774, 242) => 29
    case (621, 286) => 30
    case (468, 330) => 31
    case (315, 374) => 32
    case _ => 0

  def number32Matched(subject: (Int, Int)): Int = subject match
    case (13, 7) => 1
    case (869, 51) => 2
    case (716, 95) => 3
    case (563, 139) => 4
    case (410, 183) => 5
    case (257, 227) => 6
    case (104, 271) => 7
    case (960, 315) => 8
    case (807, 359) => 9
    case (654, 403) => 10
    case (501, 447) => 11
    case (348, 491) => 12
    case (195, 535) => 13
    case (42, 579) => 14
    case (898, 623) => 15
    case (745, 667) => 16
    case (592, 711) => 17
    case (439, 755) => 18
    case (286, 799) => 19
    case (133, 843) => 20
    case (989, 887) => 21
    case (836, 931) => 22
    case (683, 975) => 23
    case (530, 22) => 24
    case (377, 66) => 25
    case (224, 110) => 26
    case (71, 154) => 27
    case (927, 198) => 28
    case (774, 242) => 29
    case (621, 286) => 30
    case (468, 330) => 31
    case (315, 374) => 32
    case _ => 0

  def numbers32Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += number32Switched(numbers32(index)) }
    sum

  def numbers32Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += number32Matched(numbers32(index)) }
    sum

  def number128Switched(subject: (Int, Int)): Int = subject.switch:
    case (13, 7) => 1
    case (869, 51) => 2
    case (716, 95) => 3
    case (563, 139) => 4
    case (410, 183) => 5
    case (257, 227) => 6
    case (104, 271) => 7
    case (960, 315) => 8
    case (807, 359) => 9
    case (654, 403) => 10
    case (501, 447) => 11
    case (348, 491) => 12
    case (195, 535) => 13
    case (42, 579) => 14
    case (898, 623) => 15
    case (745, 667) => 16
    case (592, 711) => 17
    case (439, 755) => 18
    case (286, 799) => 19
    case (133, 843) => 20
    case (989, 887) => 21
    case (836, 931) => 22
    case (683, 975) => 23
    case (530, 22) => 24
    case (377, 66) => 25
    case (224, 110) => 26
    case (71, 154) => 27
    case (927, 198) => 28
    case (774, 242) => 29
    case (621, 286) => 30
    case (468, 330) => 31
    case (315, 374) => 32
    case (162, 418) => 33
    case (9, 462) => 34
    case (865, 506) => 35
    case (712, 550) => 36
    case (559, 594) => 37
    case (406, 638) => 38
    case (253, 682) => 39
    case (100, 726) => 40
    case (956, 770) => 41
    case (803, 814) => 42
    case (650, 858) => 43
    case (497, 902) => 44
    case (344, 946) => 45
    case (191, 990) => 46
    case (38, 37) => 47
    case (894, 81) => 48
    case (741, 125) => 49
    case (588, 169) => 50
    case (435, 213) => 51
    case (282, 257) => 52
    case (129, 301) => 53
    case (985, 345) => 54
    case (832, 389) => 55
    case (679, 433) => 56
    case (526, 477) => 57
    case (373, 521) => 58
    case (220, 565) => 59
    case (67, 609) => 60
    case (923, 653) => 61
    case (770, 697) => 62
    case (617, 741) => 63
    case (464, 785) => 64
    case (311, 829) => 65
    case (158, 873) => 66
    case (5, 917) => 67
    case (861, 961) => 68
    case (708, 8) => 69
    case (555, 52) => 70
    case (402, 96) => 71
    case (249, 140) => 72
    case (96, 184) => 73
    case (952, 228) => 74
    case (799, 272) => 75
    case (646, 316) => 76
    case (493, 360) => 77
    case (340, 404) => 78
    case (187, 448) => 79
    case (34, 492) => 80
    case (890, 536) => 81
    case (737, 580) => 82
    case (584, 624) => 83
    case (431, 668) => 84
    case (278, 712) => 85
    case (125, 756) => 86
    case (981, 800) => 87
    case (828, 844) => 88
    case (675, 888) => 89
    case (522, 932) => 90
    case (369, 976) => 91
    case (216, 23) => 92
    case (63, 67) => 93
    case (919, 111) => 94
    case (766, 155) => 95
    case (613, 199) => 96
    case (460, 243) => 97
    case (307, 287) => 98
    case (154, 331) => 99
    case (1, 375) => 100
    case (857, 419) => 101
    case (704, 463) => 102
    case (551, 507) => 103
    case (398, 551) => 104
    case (245, 595) => 105
    case (92, 639) => 106
    case (948, 683) => 107
    case (795, 727) => 108
    case (642, 771) => 109
    case (489, 815) => 110
    case (336, 859) => 111
    case (183, 903) => 112
    case (30, 947) => 113
    case (886, 991) => 114
    case (733, 38) => 115
    case (580, 82) => 116
    case (427, 126) => 117
    case (274, 170) => 118
    case (121, 214) => 119
    case (977, 258) => 120
    case (824, 302) => 121
    case (671, 346) => 122
    case (518, 390) => 123
    case (365, 434) => 124
    case (212, 478) => 125
    case (59, 522) => 126
    case (915, 566) => 127
    case (762, 610) => 128
    case _ => 0

  def number128Matched(subject: (Int, Int)): Int = subject match
    case (13, 7) => 1
    case (869, 51) => 2
    case (716, 95) => 3
    case (563, 139) => 4
    case (410, 183) => 5
    case (257, 227) => 6
    case (104, 271) => 7
    case (960, 315) => 8
    case (807, 359) => 9
    case (654, 403) => 10
    case (501, 447) => 11
    case (348, 491) => 12
    case (195, 535) => 13
    case (42, 579) => 14
    case (898, 623) => 15
    case (745, 667) => 16
    case (592, 711) => 17
    case (439, 755) => 18
    case (286, 799) => 19
    case (133, 843) => 20
    case (989, 887) => 21
    case (836, 931) => 22
    case (683, 975) => 23
    case (530, 22) => 24
    case (377, 66) => 25
    case (224, 110) => 26
    case (71, 154) => 27
    case (927, 198) => 28
    case (774, 242) => 29
    case (621, 286) => 30
    case (468, 330) => 31
    case (315, 374) => 32
    case (162, 418) => 33
    case (9, 462) => 34
    case (865, 506) => 35
    case (712, 550) => 36
    case (559, 594) => 37
    case (406, 638) => 38
    case (253, 682) => 39
    case (100, 726) => 40
    case (956, 770) => 41
    case (803, 814) => 42
    case (650, 858) => 43
    case (497, 902) => 44
    case (344, 946) => 45
    case (191, 990) => 46
    case (38, 37) => 47
    case (894, 81) => 48
    case (741, 125) => 49
    case (588, 169) => 50
    case (435, 213) => 51
    case (282, 257) => 52
    case (129, 301) => 53
    case (985, 345) => 54
    case (832, 389) => 55
    case (679, 433) => 56
    case (526, 477) => 57
    case (373, 521) => 58
    case (220, 565) => 59
    case (67, 609) => 60
    case (923, 653) => 61
    case (770, 697) => 62
    case (617, 741) => 63
    case (464, 785) => 64
    case (311, 829) => 65
    case (158, 873) => 66
    case (5, 917) => 67
    case (861, 961) => 68
    case (708, 8) => 69
    case (555, 52) => 70
    case (402, 96) => 71
    case (249, 140) => 72
    case (96, 184) => 73
    case (952, 228) => 74
    case (799, 272) => 75
    case (646, 316) => 76
    case (493, 360) => 77
    case (340, 404) => 78
    case (187, 448) => 79
    case (34, 492) => 80
    case (890, 536) => 81
    case (737, 580) => 82
    case (584, 624) => 83
    case (431, 668) => 84
    case (278, 712) => 85
    case (125, 756) => 86
    case (981, 800) => 87
    case (828, 844) => 88
    case (675, 888) => 89
    case (522, 932) => 90
    case (369, 976) => 91
    case (216, 23) => 92
    case (63, 67) => 93
    case (919, 111) => 94
    case (766, 155) => 95
    case (613, 199) => 96
    case (460, 243) => 97
    case (307, 287) => 98
    case (154, 331) => 99
    case (1, 375) => 100
    case (857, 419) => 101
    case (704, 463) => 102
    case (551, 507) => 103
    case (398, 551) => 104
    case (245, 595) => 105
    case (92, 639) => 106
    case (948, 683) => 107
    case (795, 727) => 108
    case (642, 771) => 109
    case (489, 815) => 110
    case (336, 859) => 111
    case (183, 903) => 112
    case (30, 947) => 113
    case (886, 991) => 114
    case (733, 38) => 115
    case (580, 82) => 116
    case (427, 126) => 117
    case (274, 170) => 118
    case (121, 214) => 119
    case (977, 258) => 120
    case (824, 302) => 121
    case (671, 346) => 122
    case (518, 390) => 123
    case (365, 434) => 124
    case (212, 478) => 125
    case (59, 522) => 126
    case (915, 566) => 127
    case (762, 610) => 128
    case _ => 0

  def numbers128Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += number128Switched(numbers128(index)) }
    sum

  def numbers128Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += number128Matched(numbers128(index)) }
    sum

  val lines16: Array[(String, Char)]^{} = sonnetPairs(16)
  val lines64: Array[(String, Char)]^{} = sonnetPairs(64)
  val numbers16: Array[(Int, Int)]^{} = numberPairs(16)
  val numbers64: Array[(Int, Int)]^{} = numberPairs(64)

  def line16Switched(subject: (String, Char)): Int = subject.switch:
    case ("sonnet-100", 'i') => 1
    case ("sonnet-101", 'v') => 2
    case ("sonnet-102", 'x') => 3
    case ("sonnet-103", 'l') => 4
    case ("sonnet-104", 'i') => 5
    case ("sonnet-105", 'v') => 6
    case ("sonnet-106", 'x') => 7
    case ("sonnet-107", 'l') => 8
    case ("sonnet-108", 'i') => 9
    case ("sonnet-109", 'v') => 10
    case ("sonnet-110", 'x') => 11
    case ("sonnet-111", 'l') => 12
    case ("sonnet-112", 'i') => 13
    case ("sonnet-113", 'v') => 14
    case ("sonnet-114", 'x') => 15
    case ("sonnet-115", 'l') => 16
    case _ => 0

  def line16Matched(subject: (String, Char)): Int = subject match
    case ("sonnet-100", 'i') => 1
    case ("sonnet-101", 'v') => 2
    case ("sonnet-102", 'x') => 3
    case ("sonnet-103", 'l') => 4
    case ("sonnet-104", 'i') => 5
    case ("sonnet-105", 'v') => 6
    case ("sonnet-106", 'x') => 7
    case ("sonnet-107", 'l') => 8
    case ("sonnet-108", 'i') => 9
    case ("sonnet-109", 'v') => 10
    case ("sonnet-110", 'x') => 11
    case ("sonnet-111", 'l') => 12
    case ("sonnet-112", 'i') => 13
    case ("sonnet-113", 'v') => 14
    case ("sonnet-114", 'x') => 15
    case ("sonnet-115", 'l') => 16
    case _ => 0

  def lines16Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += line16Switched(lines16(index)) }
    sum

  def lines16Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += line16Matched(lines16(index)) }
    sum

  def line64Switched(subject: (String, Char)): Int = subject.switch:
    case ("sonnet-100", 'i') => 1
    case ("sonnet-101", 'v') => 2
    case ("sonnet-102", 'x') => 3
    case ("sonnet-103", 'l') => 4
    case ("sonnet-104", 'i') => 5
    case ("sonnet-105", 'v') => 6
    case ("sonnet-106", 'x') => 7
    case ("sonnet-107", 'l') => 8
    case ("sonnet-108", 'i') => 9
    case ("sonnet-109", 'v') => 10
    case ("sonnet-110", 'x') => 11
    case ("sonnet-111", 'l') => 12
    case ("sonnet-112", 'i') => 13
    case ("sonnet-113", 'v') => 14
    case ("sonnet-114", 'x') => 15
    case ("sonnet-115", 'l') => 16
    case ("sonnet-116", 'i') => 17
    case ("sonnet-117", 'v') => 18
    case ("sonnet-118", 'x') => 19
    case ("sonnet-119", 'l') => 20
    case ("sonnet-120", 'i') => 21
    case ("sonnet-121", 'v') => 22
    case ("sonnet-122", 'x') => 23
    case ("sonnet-123", 'l') => 24
    case ("sonnet-124", 'i') => 25
    case ("sonnet-125", 'v') => 26
    case ("sonnet-126", 'x') => 27
    case ("sonnet-127", 'l') => 28
    case ("sonnet-128", 'i') => 29
    case ("sonnet-129", 'v') => 30
    case ("sonnet-130", 'x') => 31
    case ("sonnet-131", 'l') => 32
    case ("sonnet-132", 'i') => 33
    case ("sonnet-133", 'v') => 34
    case ("sonnet-134", 'x') => 35
    case ("sonnet-135", 'l') => 36
    case ("sonnet-136", 'i') => 37
    case ("sonnet-137", 'v') => 38
    case ("sonnet-138", 'x') => 39
    case ("sonnet-139", 'l') => 40
    case ("sonnet-140", 'i') => 41
    case ("sonnet-141", 'v') => 42
    case ("sonnet-142", 'x') => 43
    case ("sonnet-143", 'l') => 44
    case ("sonnet-144", 'i') => 45
    case ("sonnet-145", 'v') => 46
    case ("sonnet-146", 'x') => 47
    case ("sonnet-147", 'l') => 48
    case ("sonnet-148", 'i') => 49
    case ("sonnet-149", 'v') => 50
    case ("sonnet-150", 'x') => 51
    case ("sonnet-151", 'l') => 52
    case ("sonnet-152", 'i') => 53
    case ("sonnet-153", 'v') => 54
    case ("sonnet-154", 'x') => 55
    case ("sonnet-155", 'l') => 56
    case ("sonnet-156", 'i') => 57
    case ("sonnet-157", 'v') => 58
    case ("sonnet-158", 'x') => 59
    case ("sonnet-159", 'l') => 60
    case ("sonnet-160", 'i') => 61
    case ("sonnet-161", 'v') => 62
    case ("sonnet-162", 'x') => 63
    case ("sonnet-163", 'l') => 64
    case _ => 0

  def line64Matched(subject: (String, Char)): Int = subject match
    case ("sonnet-100", 'i') => 1
    case ("sonnet-101", 'v') => 2
    case ("sonnet-102", 'x') => 3
    case ("sonnet-103", 'l') => 4
    case ("sonnet-104", 'i') => 5
    case ("sonnet-105", 'v') => 6
    case ("sonnet-106", 'x') => 7
    case ("sonnet-107", 'l') => 8
    case ("sonnet-108", 'i') => 9
    case ("sonnet-109", 'v') => 10
    case ("sonnet-110", 'x') => 11
    case ("sonnet-111", 'l') => 12
    case ("sonnet-112", 'i') => 13
    case ("sonnet-113", 'v') => 14
    case ("sonnet-114", 'x') => 15
    case ("sonnet-115", 'l') => 16
    case ("sonnet-116", 'i') => 17
    case ("sonnet-117", 'v') => 18
    case ("sonnet-118", 'x') => 19
    case ("sonnet-119", 'l') => 20
    case ("sonnet-120", 'i') => 21
    case ("sonnet-121", 'v') => 22
    case ("sonnet-122", 'x') => 23
    case ("sonnet-123", 'l') => 24
    case ("sonnet-124", 'i') => 25
    case ("sonnet-125", 'v') => 26
    case ("sonnet-126", 'x') => 27
    case ("sonnet-127", 'l') => 28
    case ("sonnet-128", 'i') => 29
    case ("sonnet-129", 'v') => 30
    case ("sonnet-130", 'x') => 31
    case ("sonnet-131", 'l') => 32
    case ("sonnet-132", 'i') => 33
    case ("sonnet-133", 'v') => 34
    case ("sonnet-134", 'x') => 35
    case ("sonnet-135", 'l') => 36
    case ("sonnet-136", 'i') => 37
    case ("sonnet-137", 'v') => 38
    case ("sonnet-138", 'x') => 39
    case ("sonnet-139", 'l') => 40
    case ("sonnet-140", 'i') => 41
    case ("sonnet-141", 'v') => 42
    case ("sonnet-142", 'x') => 43
    case ("sonnet-143", 'l') => 44
    case ("sonnet-144", 'i') => 45
    case ("sonnet-145", 'v') => 46
    case ("sonnet-146", 'x') => 47
    case ("sonnet-147", 'l') => 48
    case ("sonnet-148", 'i') => 49
    case ("sonnet-149", 'v') => 50
    case ("sonnet-150", 'x') => 51
    case ("sonnet-151", 'l') => 52
    case ("sonnet-152", 'i') => 53
    case ("sonnet-153", 'v') => 54
    case ("sonnet-154", 'x') => 55
    case ("sonnet-155", 'l') => 56
    case ("sonnet-156", 'i') => 57
    case ("sonnet-157", 'v') => 58
    case ("sonnet-158", 'x') => 59
    case ("sonnet-159", 'l') => 60
    case ("sonnet-160", 'i') => 61
    case ("sonnet-161", 'v') => 62
    case ("sonnet-162", 'x') => 63
    case ("sonnet-163", 'l') => 64
    case _ => 0

  def lines64Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += line64Switched(lines64(index)) }
    sum

  def lines64Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += line64Matched(lines64(index)) }
    sum

  def number16Switched(subject: (Int, Int)): Int = subject.switch:
    case (13, 7) => 1
    case (869, 51) => 2
    case (716, 95) => 3
    case (563, 139) => 4
    case (410, 183) => 5
    case (257, 227) => 6
    case (104, 271) => 7
    case (960, 315) => 8
    case (807, 359) => 9
    case (654, 403) => 10
    case (501, 447) => 11
    case (348, 491) => 12
    case (195, 535) => 13
    case (42, 579) => 14
    case (898, 623) => 15
    case (745, 667) => 16
    case _ => 0

  def number16Matched(subject: (Int, Int)): Int = subject match
    case (13, 7) => 1
    case (869, 51) => 2
    case (716, 95) => 3
    case (563, 139) => 4
    case (410, 183) => 5
    case (257, 227) => 6
    case (104, 271) => 7
    case (960, 315) => 8
    case (807, 359) => 9
    case (654, 403) => 10
    case (501, 447) => 11
    case (348, 491) => 12
    case (195, 535) => 13
    case (42, 579) => 14
    case (898, 623) => 15
    case (745, 667) => 16
    case _ => 0

  def numbers16Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += number16Switched(numbers16(index)) }
    sum

  def numbers16Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += number16Matched(numbers16(index)) }
    sum

  def number64Switched(subject: (Int, Int)): Int = subject.switch:
    case (13, 7) => 1
    case (869, 51) => 2
    case (716, 95) => 3
    case (563, 139) => 4
    case (410, 183) => 5
    case (257, 227) => 6
    case (104, 271) => 7
    case (960, 315) => 8
    case (807, 359) => 9
    case (654, 403) => 10
    case (501, 447) => 11
    case (348, 491) => 12
    case (195, 535) => 13
    case (42, 579) => 14
    case (898, 623) => 15
    case (745, 667) => 16
    case (592, 711) => 17
    case (439, 755) => 18
    case (286, 799) => 19
    case (133, 843) => 20
    case (989, 887) => 21
    case (836, 931) => 22
    case (683, 975) => 23
    case (530, 22) => 24
    case (377, 66) => 25
    case (224, 110) => 26
    case (71, 154) => 27
    case (927, 198) => 28
    case (774, 242) => 29
    case (621, 286) => 30
    case (468, 330) => 31
    case (315, 374) => 32
    case (162, 418) => 33
    case (9, 462) => 34
    case (865, 506) => 35
    case (712, 550) => 36
    case (559, 594) => 37
    case (406, 638) => 38
    case (253, 682) => 39
    case (100, 726) => 40
    case (956, 770) => 41
    case (803, 814) => 42
    case (650, 858) => 43
    case (497, 902) => 44
    case (344, 946) => 45
    case (191, 990) => 46
    case (38, 37) => 47
    case (894, 81) => 48
    case (741, 125) => 49
    case (588, 169) => 50
    case (435, 213) => 51
    case (282, 257) => 52
    case (129, 301) => 53
    case (985, 345) => 54
    case (832, 389) => 55
    case (679, 433) => 56
    case (526, 477) => 57
    case (373, 521) => 58
    case (220, 565) => 59
    case (67, 609) => 60
    case (923, 653) => 61
    case (770, 697) => 62
    case (617, 741) => 63
    case (464, 785) => 64
    case _ => 0

  def number64Matched(subject: (Int, Int)): Int = subject match
    case (13, 7) => 1
    case (869, 51) => 2
    case (716, 95) => 3
    case (563, 139) => 4
    case (410, 183) => 5
    case (257, 227) => 6
    case (104, 271) => 7
    case (960, 315) => 8
    case (807, 359) => 9
    case (654, 403) => 10
    case (501, 447) => 11
    case (348, 491) => 12
    case (195, 535) => 13
    case (42, 579) => 14
    case (898, 623) => 15
    case (745, 667) => 16
    case (592, 711) => 17
    case (439, 755) => 18
    case (286, 799) => 19
    case (133, 843) => 20
    case (989, 887) => 21
    case (836, 931) => 22
    case (683, 975) => 23
    case (530, 22) => 24
    case (377, 66) => 25
    case (224, 110) => 26
    case (71, 154) => 27
    case (927, 198) => 28
    case (774, 242) => 29
    case (621, 286) => 30
    case (468, 330) => 31
    case (315, 374) => 32
    case (162, 418) => 33
    case (9, 462) => 34
    case (865, 506) => 35
    case (712, 550) => 36
    case (559, 594) => 37
    case (406, 638) => 38
    case (253, 682) => 39
    case (100, 726) => 40
    case (956, 770) => 41
    case (803, 814) => 42
    case (650, 858) => 43
    case (497, 902) => 44
    case (344, 946) => 45
    case (191, 990) => 46
    case (38, 37) => 47
    case (894, 81) => 48
    case (741, 125) => 49
    case (588, 169) => 50
    case (435, 213) => 51
    case (282, 257) => 52
    case (129, 301) => 53
    case (985, 345) => 54
    case (832, 389) => 55
    case (679, 433) => 56
    case (526, 477) => 57
    case (373, 521) => 58
    case (220, 565) => 59
    case (67, 609) => 60
    case (923, 653) => 61
    case (770, 697) => 62
    case (617, 741) => 63
    case (464, 785) => 64
    case _ => 0

  def numbers64Switched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += number64Switched(numbers64(index)) }
    sum

  def numbers64Matched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += number64Matched(numbers64(index)) }
    sum
