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
┃    Soundness, version 0.64.0.                                                                    ┃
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
package bitumen


import soundness.*
import rudiments.occupied // the suite proves its fixture lists non-empty once
import filesystemBackends.javaBaseFilesystem

import java.nio.file as jnf

import galilei.javaPath

import codepages.asciiCodepage
import strategies.throwUnsafely
import denominative.dysasymptotics.linearSize
import denominative.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with

object Tests extends Suite("tar", m"Bitumen Tests"):
  def run(): Unit =
    suite(m"Entry names"):
      import errorDiagnostics.stackTracesDiagnostics

      test(m"a name which climbs out of the archive is a bad name"):
        capture[Tar.Error](Tarfile.decodePath(t"../escape.txt")).reason
      . assert(_ == Tar.Error.Reason.BadName(t"../escape.txt"))

      test(m"an absolute name is a bad name"):
        capture[Tar.Error](Tarfile.decodePath(t"/etc/passwd")).reason
      . assert(_ == Tar.Error.Reason.BadName(t"/etc/passwd"))

      test(m"a name which climbs after a directory is a bad name"):
        capture[Tar.Error](Tarfile.decodePath(t"bin/../../escape.txt")).reason
      . assert(_ == Tar.Error.Reason.BadName(t"bin/../../escape.txt"))

      test(m"a relative name decodes to the path its literal makes"):
        Tarfile.decodePath(t"bin/run") == (? / "bin" / "run": Relative on Tar)
      . assert(identity)

    val helloFile = Tar.Entry.File
                     ( path  = ? / "hello.txt",
                       mode  = UnixMode(),
                       user  = UnixUser(0),
                       group = UnixGroup(0),
                       mtime = 0.bits.u32,
                       data  = Archive.Body(t"hello".in[Data]) )

    val emptyDir = Tar.Entry.Directory
                    ( path  = ? / "data",
                      mode  = UnixMode(),
                      user  = UnixUser(0),
                      group = UnixGroup(0),
                      mtime = 0.bits.u32 )

    suite(m"USTAR header writing"):
      val blocks = Tarfile(List(helloFile)).source[Data].chain.to[List].stdlib
      val header = blocks.head

      test(m"USTAR magic at offset 257"):
        header.segment(257.z till 263.z).to[List].map(_.toChar)
      . assert(_ == List('u', 's', 't', 'a', 'r', '\u0000'))

      test(m"version 00 at offset 263"):
        header.segment(263.z till 265.z).to[List].map(_.toChar)
      . assert(_ == List('0', '0'))

      test(m"file type flag at offset 156"):
        header.sized[512].let(_(156.z).toChar)
      . assert(_ == '0')

      test(m"name field starts with hello.txt"):
        header.segment(0.z till 9.z).to[List].map(_.toChar)
      . assert(_ == List('h', 'e', 'l', 'l', 'o', '.', 't', 'x', 't'))

      test(m"single-file archive emits 4 blocks"):
        blocks.size
      . assert(_ == 4)

      test(m"single-file archive is 2048 bytes"):
        blocks.map(_.length).sum
      . assert(_ == 2048)

    suite(m"Entry construction"):
      test(m"an entry without a timestamp is stamped by the timekeeper in scope"):
        given clock: Timekeeper = () => 86_400_000L
        Tar.Entry(? / "README", t"Read me first".in[Data])
      . matches:
          case file: Tar.Entry.File if file.mtime.long == 86_400L =>

      test(m"an entry without a timestamp is stamped with the current time"):
        Tar.Entry(? / "README", t"Read me first".in[Data])
      . matches:
          case file: Tar.Entry.File if file.mtime.long > 0L =>

      test(m"an entry at an explicit timestamp records it in seconds"):
        import abstractables.epochMillisecondsAbstractable
        Tar.Entry.at(? / "README", t"Read me first".in[Data], 86400000L)
      . matches:
          case file: Tar.Entry.File if file.mtime.long == 86400L =>

    suite(m"Multi-entry archive"):
      val blocks = Tarfile(List(helloFile, emptyDir)).source[Data].chain.to[List].stdlib

      test(m"file + directory + two trailing zero blocks = 5 blocks"):
        blocks.size
      . assert(_ == 5)

      test(m"directory entry has type flag 5"):
        blocks(2).sized[512].let(_(156.z).toChar)
      . assert(_ == '5')

      test(m"directory entryName ends with /"):
        blocks(2).segment(0.z till 5.z).to[List].map(_.toChar)
      . assert(_ == List('d', 'a', 't', 'a', '/'))

    suite(m"PAX extended headers for long names"):
      val longPath: Text = "a".repeat(150).nn.tt
      val longFile = Tar.Entry.File
                      ( path  = longPath.as[Relative on Tar],
                        mode  = UnixMode(),
                        user  = UnixUser(0),
                        group = UnixGroup(0),
                        mtime = 0.bits.u32,
                        data  = Archive.Body() )
      val blocks = Tarfile(List(longFile)).source[Data].chain.to[List].stdlib

      test(m"long name: 5 blocks (PAX header/data, regular, 2 zero)"):
        blocks.size
      . assert(_ == 5)

      test(m"PAX header has type flag 'x' at offset 156"):
        blocks(0).sized[512].let(_(156.z).toChar)
      . assert(_ == 'x')

      test(m"PAX header name is PaxHeaders/0"):
        blocks(0).segment(0.z till 13.z).to[List].map(_.toChar)
      . assert(_ == List('P', 'a', 'x', 'H', 'e', 'a', 'd', 'e', 'r', 's', '/', '0', '\u0000'))

      test(m"PAX record begins with decimal length prefix '160 path='"):
        blocks(1).segment(0.z till 9.z).to[List].map(_.toChar)
      . assert(_ == List('1', '6', '0', ' ', 'p', 'a', 't', 'h', '='))

      test(m"PAX record ends with newline at offset 159"):
        blocks(1).sized[512].let(_(159.z).toChar)
      . assert(_ == '\n')

      test(m"regular header (block 2) has type flag '0' for the file"):
        blocks(2).sized[512].let(_(156.z).toChar)
      . assert(_ == '0')

      test(m"regular header name bytes 0, 99 both 'a' (truncated to 100)"):
        (blocks(2).sized[512].let(_(0.z).toChar), blocks(2).sized[512].let(_(99.z).toChar))
      . assert(_ == ('a', 'a'))

    suite(m"PAX extended headers for long link targets"):
      val longTarget: Text = "b".repeat(150).nn.tt
      val longSymlink = Tar.Entry.Symlink
                         ( path   = ? / "link",
                           mode   = UnixMode(),
                           user   = UnixUser(0),
                           group  = UnixGroup(0),
                           mtime  = 0.bits.u32,
                           target = longTarget )
      val blocks = Tarfile(List(longSymlink)).source[Data].chain.to[List].stdlib

      test(m"long linkpath: 5 blocks (PAX header/data, symlink, 2 zero)"):
        blocks.size
      . assert(_ == 5)

      test(m"PAX header type flag is 'x'"):
        blocks(0).sized[512].let(_(156.z).toChar)
      . assert(_ == 'x')

      test(m"PAX record uses the linkpath keyword"):
        blocks(1).segment(0.z till 13.z).to[List].map(_.toChar)
      . assert(_ == List('1', '6', '4', ' ', 'l', 'i', 'n', 'k', 'p', 'a', 't', 'h', '='))

      test(m"regular header (block 2) has type flag '2' for the symlink"):
        blocks(2).sized[512].let(_(156.z).toChar)
      . assert(_ == '2')

      test(m"regular header link target bytes 157, 256 both 'b' (trunc 100)"):
        (blocks(2).sized[512].let(_(157.z).toChar), blocks(2).sized[512].let(_(256.z).toChar))
      . assert(_ == ('b', 'b'))

    suite(m"Reader: round-trip a single file through a pull endpoint"):
      val bytes: Data = Tarfile(List(helloFile)).source[Data].memoize
      val entries = Tarfile.read(Stream(bytes.batched(7).to[Chain])).to[List].stdlib

      test(m"streamed reader produces one entry"):
        entries.length
      . assert(_ == 1)

      test(m"streamed file data round-trips across odd chunk boundaries"):
        entries.head match
          case f: Tar.Entry.File => f.data.memoize.ascii.s
          case _                => ""
      . assert(_ == "hello")

    suite(m"Reader: large payloads stream in bounded chunks"):
      val big: Data = Array.fill[Byte](200000)(42)
      val bigFile = Tar.Entry.File
                     ( path  = ? / "big.bin",
                       mode  = UnixMode(),
                       user  = UnixUser(0),
                       group = UnixGroup(0),
                       mtime = 0.bits.u32,
                       data  = Archive.Body(big) )
      val bytes: Data = Tarfile(List(bigFile)).source[Data].memoize

      test(m"a 200kB body arrives as multiple chunks"):
        Tarfile.read(Stream(bytes.batched(8192).to[Chain])).to[List].stdlib.head match
          case f: Tar.Entry.File => f.data.chunks.size
          case _                 => 0
      . assert(_ > 1)

      test(m"the chunks reassemble the payload exactly"):
        Tarfile.read(Stream(bytes.batched(8192).to[Chain])).to[List].stdlib.head match
          case f: Tar.Entry.File => f.data.size
          case _                 => 0
      . assert(_ == 200000)

    suite(m"Reader: round-trip a single file"):
      val bytes = Tarfile(List(helloFile)).source[Data].chain
      val entries = Tarfile.read(Stream(bytes)).to[List].stdlib

      test(m"reader produces one entry"):
        entries.length
      . assert(_ == 1)

      test(m"entry is a File"):
        entries.head.isInstanceOf[Tar.Entry.File]
      . assert(_ == true)

      test(m"file name round-trips"):
        entries.head.entryName
      . assert(_ == t"hello.txt")

      test(m"file data round-trips"):
        entries.head match
          case f: Tar.Entry.File => f.data.memoize.ascii.s
          case _                => ""
      . assert(_ == "hello")

    suite(m"Reader: round-trip multiple entries"):
      val bytes = Tarfile(List(helloFile, emptyDir)).source[Data].chain
      val entries = Tarfile.read(Stream(bytes)).to[List].stdlib

      test(m"two entries"):
        entries.length
      . assert(_ == 2)

      test(m"first is File"):
        entries(0).isInstanceOf[Tar.Entry.File]
      . assert(_ == true)

      test(m"second is Directory"):
        entries(1).isInstanceOf[Tar.Entry.Directory]
      . assert(_ == true)

      test(m"directory name has no trailing slash after read"):
        entries(1) match
          case d: Tar.Entry.Directory => d.path.show
          case _                     => t""
      . assert(_ == t"data")

    suite(m"Reader: PAX long name round-trip"):
      val longPath: Text = "a".repeat(150).nn.tt
      val longFile = Tar.Entry.File
                      ( path  = longPath.as[Relative on Tar],
                        mode  = UnixMode(),
                        user  = UnixUser(0),
                        group = UnixGroup(0),
                        mtime = 0.bits.u32,
                        data  = Archive.Body() )

      val bytes = Tarfile(List(longFile)).source[Data].chain
      val entries = Tarfile.read(Stream(bytes)).to[List].stdlib

      test(m"reader produces one entry (PAX consumed silently)"):
        entries.length
      . assert(_ == 1)

      test(m"long path is preserved via PAX override"):
        entries.head.entryName
      . assert(_ == longPath)

    suite(m"Reader: PAX long linkpath round-trip"):
      val longTarget: Text = "b".repeat(150).nn.tt
      val longSymlink = Tar.Entry.Symlink
                         ( path   = ? / "link",
                           mode   = UnixMode(),
                           user   = UnixUser(0),
                           group  = UnixGroup(0),
                           mtime  = 0.bits.u32,
                           target = longTarget )

      val bytes = Tarfile(List(longSymlink)).source[Data].chain
      val entries = Tarfile.read(Stream(bytes)).to[List].stdlib

      test(m"single Symlink entry emitted"):
        entries.head.isInstanceOf[Tar.Entry.Symlink]
      . assert(_ == true)

      test(m"linkpath is preserved via PAX override"):
        entries.head match
          case s: Tar.Entry.Symlink => s.target
          case _                   => t""
      . assert(_ == longTarget)

    suite(m"Reader: mode, user, group round-trip"):
      val executable = Tar.Entry.File
                        ( path  = ? / "bin",
                          mode  = UnixMode(ownerExec = true, groupExec = true, otherExec = true),
                          user  = UnixUser(1000, t"hamlet"),
                          group = UnixGroup(1000, t"hamlet"),
                          mtime = 12345.bits.u32,
                          data  = Archive.Body(t"#!/bin/sh\n".in[Data]) )

      val bytes = Tarfile(List(executable)).source[Data].chain
      val entries = Tarfile.read(Stream(bytes)).to[List].stdlib

      test(m"mode bits round-trip"):
        entries.head match
          case f: Tar.Entry.File => f.mode.ownerExec && f.mode.groupExec && f.mode.otherExec
          case _                => false
      . assert(_ == true)

      test(m"uid round-trips"):
        entries.head match
          case f: Tar.Entry.File => f.user.value
          case _                => 0
      . assert(_ == 1000)

      test(m"uname round-trips"):
        entries.head match
          case f: Tar.Entry.File => f.user.name.or(t"")
          case _                => t""
      . assert(_ == t"hamlet")

      test(m"mtime round-trips"):
        entries.head match
          case f: Tar.Entry.File => f.mtime
          case _                => 0.bits.u32
      . assert(_ == 12345.bits.u32)

    suite(m"Reader: error cases"):
      import errorDiagnostics.emptyDiagnostics

      test(m"bad checksum is detected"):
        val good = Universal.cast[List[Data]](Tarfile(List(helloFile)).source[Data].chain.to[List]).occupied.or(panic(m"a tar has blocks"))
        val corrupted: List[Data] = List.prepend(good.tail, good.stdlib.head.define(Prim, 'Z'.toByte))
        capture[Tar.Error](Tarfile.read(Stream(corrupted.to[Chain])).to[List].stdlib).reason
      . assert: r =>
          r.isInstanceOf[Tar.Error.Reason.BadChecksum]
            || r.isInstanceOf[Tar.Error.Reason.BadName]

      case class TarIssues(reasons: List[Tar.Error.Reason] = Nil)(using Diagnostics)
      extends Error(m"${reasons.size} tar issues"):
        def +(reason: Tar.Error.Reason): TarIssues = TarIssues(reasons :+ reason)

      // Inline, with a directly-constructed `Validate`; see rep/DECISIONS.md.
      inline def collectTar(inline block: Unit raises Tar.Error tracks Text): TarIssues =
        Validate[TarIssues, [r] =>> r raises Tar.Error, Text]
          (TarIssues(), { case error: Tar.Error => accrual + error.reason })
        . protect(block)

      test(m"a bad checksum accrues exactly one error, with no parse cascade"):
        // A corrupt block cannot be trusted for anything, so nothing in it is parsed: no
        // BadName/BadOctal cascade follows the checksum failure.
        val good = Universal.cast[List[Data]](Tarfile(List(helloFile)).source[Data].chain.to[List]).occupied.or(panic(m"a tar has blocks"))
        val corrupted: List[Data] = List.prepend(good.tail, good.stdlib.head.define(Prim, 'Z'.toByte))
        collectTar { Tarfile.read(Stream(corrupted.to[Chain])).to[List].stdlib; () }.reasons
      . assert: reasons =>
          reasons.size == 1 && reasons.head.lay(false)(_.isInstanceOf[Tar.Error.Reason.BadChecksum])

      test(m"an unknown type flag degrades to a file, never a directory"):
        val good = Universal.cast[List[Data]](Tarfile(List(helloFile)).source[Data].chain.to[List]).occupied.or(panic(m"a tar has blocks"))
        // Patch the type flag to an unrecognised value and restamp the checksum
        // (bytes 148-156 count as spaces; "%06o\0 " format).
        val block = good.stdlib.head
        var sum = 0L

        block.extent.each: i =>
          sum +=
            ( if i.n0 >= 148 && i.n0 < 156 then 0x20
              else if i.n0 == 156 then 'q'.toByte & 0xff
              else block(i) & 0xff )

        val octal: String = java.lang.Long.toOctalString(sum).nn
        val padded: String = "000000".substring(octal.length).nn + octal
        val patchedBlock = Array.thaw(block)
        patchedBlock(156) = 'q'.toByte
        (0 until 6).each { i => patchedBlock(148 + i) = padded.charAt(i).toByte }
        patchedBlock(154) = 0.toByte
        patchedBlock(155) = ' '.toByte
        val patched: List[Data] = List.prepend(good.tail, Array.freeze(patchedBlock))

        var entries: scala.collection.immutable.List[bitumen.Tar.Entry] = scala.Nil
        val issues = collectTar:
          entries = Tarfile.read(Stream(patched.to[Chain])).to[List].stdlib
          ()

        ( issues.reasons.size,
          issues.reasons.head.let(_.isInstanceOf[Tar.Error.Reason.UnknownTypeFlag]),
          entries.headOption.map(_.isInstanceOf[Tar.Entry.File]) )
      . assert(_ == (1, true, Some(true)))

    suite(m"PAX: long uname / gname round-trip"):
      val longName: Text = "u".repeat(40).nn.tt
      val longGroup: Text = "g".repeat(40).nn.tt

      val file = Tar.Entry.File
                  ( path  = ? / "a",
                    mode  = UnixMode(),
                    user  = UnixUser(1000, longName),
                    group = UnixGroup(1000, longGroup),
                    mtime = 0.bits.u32,
                    data  = Archive.Body() )

      val blocks = Tarfile(List(file)).source[Data].chain.to[List].stdlib

      test(m"long uname triggers a PAX header (extra block emitted)"):
        blocks.size
      . assert(_ == 5)

      test(m"PAX record contains uname keyword"):
        blocks(1).segment(0.z till 80.z).utf8.s.contains("uname=")
      . assert(_ == true)

      test(m"PAX record contains gname keyword"):
        blocks(1).segment(0.z till 256.z).utf8.s.contains("gname=")
      . assert(_ == true)

      test(m"long uname round-trips via reader"):
        val entries = Tarfile.read(Iterator.from(blocks.iterator).stream).to[List].stdlib
        entries.head match
          case f: Tar.Entry.File => f.user.name.or(t"")
          case _                => t""
      . assert(_ == longName)

      test(m"long gname round-trips via reader"):
        val entries = Tarfile.read(Iterator.from(blocks.iterator).stream).to[List].stdlib
        entries.head match
          case f: Tar.Entry.File => f.group.name.or(t"")
          case _                => t""
      . assert(_ == longGroup)

    suite(m"GNU long-name: writer emits 'L' block and round-trips"):
      val longPath: Text = "a".repeat(150).nn.tt
      val longFile = Tar.Entry.File
                      ( path  = longPath.as[Relative on Tar],
                        mode  = UnixMode(),
                        user  = UnixUser(0),
                        group = UnixGroup(0),
                        mtime = 0.bits.u32,
                        data  = Archive.Body() )

      val tar = Tarfile(List(longFile), LongNameFormat.Gnu)
      val blocks = tar.source[Data].chain.to[List].stdlib

      test(m"first block has 'L' type flag at offset 156"):
        blocks(0).sized[512].let(_(156.z).toChar)
      . assert(_ == 'L')

      test(m"first block has name '././@LongLink'"):
        blocks(0).segment(0.z till 13.z).ascii.s
      . assert(_ == "././@LongLink")

      test(m"second block holds the long name (first byte 'a')"):
        blocks(1).sized[512].let(_(0.z).toChar)
      . assert(_ == 'a')

      test(m"third block is the regular file header (typeflag '0')"):
        blocks(2).sized[512].let(_(156.z).toChar)
      . assert(_ == '0')

      test(m"long path round-trips via reader honouring 'L'"):
        Tarfile.read(Iterator.from(blocks.iterator).stream).to[List].stdlib.head.entryName
      . assert(_ == longPath)

    suite(m"GNU long-name: 'K' block emitted for long link target"):
      val longTarget: Text = "b".repeat(150).nn.tt
      val longSymlink = Tar.Entry.Symlink
                         ( path   = ? / "link",
                           mode   = UnixMode(),
                           user   = UnixUser(0),
                           group  = UnixGroup(0),
                           mtime  = 0.bits.u32,
                           target = longTarget )

      val tar = Tarfile(List(longSymlink), LongNameFormat.Gnu)
      val blocks = tar.source[Data].chain.to[List].stdlib

      test(m"first block has 'K' type flag"):
        blocks(0).sized[512].let(_(156.z).toChar)
      . assert(_ == 'K')

      test(m"long link target round-trips via reader honouring 'K'"):
        Tarfile.read(Iterator.from(blocks.iterator).stream).to[List].stdlib.head match
          case s: Tar.Entry.Symlink => s.target
          case _                   => t""
      . assert(_ == longTarget)

    suite(m"PAX: atime / ctime / sub-second mtime round-trip via .pax field"):
      val file = Tar.Entry.File
                  ( path  = ? / "clock",
                    mode  = UnixMode(),
                    user  = UnixUser(0),
                    group = UnixGroup(0),
                    mtime = 1234567890.bits.u32,
                    data  = Archive.Body(),
                    pax   = Map
                             ( t"atime"   -> t"1700000000.500000000",
                               t"ctime"   -> t"1700000001.250000000",
                               t"mtime"   -> t"1234567890.987654321",
                               t"comment" -> t"a test file" ) )

      val bytes = Tarfile(List(file)).source[Data].chain
      val entries = Tarfile.read(Stream(bytes)).to[List].stdlib

      test(m"atime round-trips"):
        entries.head match
          case f: Tar.Entry.File => f.pax.at(t"atime").or(t"")
          case _                => t""
      . assert(_ == t"1700000000.500000000")

      test(m"ctime round-trips"):
        entries.head match
          case f: Tar.Entry.File => f.pax.at(t"ctime").or(t"")
          case _                => t""
      . assert(_ == t"1700000001.250000000")

      test(m"mtime sub-second portion round-trips"):
        entries.head match
          case f: Tar.Entry.File => f.pax.at(t"mtime").or(t"")
          case _                => t""
      . assert(_ == t"1234567890.987654321")

      test(m"comment round-trips"):
        entries.head match
          case f: Tar.Entry.File => f.pax.at(t"comment").or(t"")
          case _                => t""
      . assert(_ == t"a test file")

    suite(m"External tar reads archives produced by Bitumen"):
      import systems.javaBaseSystem
      import temporaryDirectories.systemTemporaryDirectory
      import workingDirectories.javaBaseWorkingDirectory
      import environments.javaBaseEnvironment
      import logging.silentLogging
      import filesystemOptions.dereferenceSymlinks
      import filesystemOptions.overwritePreexisting
      import filesystemOptions.createParents
      import filesystemOptions.deleteRecursively

      // `check`, not `assert`: an `assert` may be deferred to run after the loan has wiped the
      // scratch directory, and `check` always runs inline, within it.
      temporaryDirectory[Path on Local].open[Scratch](Read & Write): scratch ?=>
        val workDir: Path on Local = scratch.stem

        def writeArchive(tar: Tarfile, name: Text): Path on Local =
          val path = workDir / name
          if path.existent() then path.delete()
          path.create[File]()
          path.open[File](Write): handle ?=> handle.write(tar)
          path

        def listing(path: Path on Local): List[Text] =
          Array.unsafeFrozen(sh"tar -tf $path".exec[Text]().s.split('\n').nn).to[List]
            .map(_.nn.tt)
            .filter(!_.s.isEmpty)

        test(m"single-file archive lists hello.txt"):
          listing(writeArchive(Tarfile(List(helloFile)), t"hello.tar"))
        . check(_ == List(t"hello.txt"))

        test(m"directory archive lists data/"):
          listing(writeArchive(Tarfile(List(emptyDir)), t"dir.tar"))
        . check(_ == List(t"data/"))

        test(m"file + directory archive lists both"):
          listing(writeArchive(Tarfile(List(helloFile, emptyDir)), t"both.tar"))
        . check(_ == List(t"hello.txt", t"data/"))

        val longPathA: Text = "a".repeat(150).nn.tt
        val longPathB: Text = "b".repeat(150).nn.tt

        val longFileA = Tar.Entry.File
                         ( path  = longPathA.as[Relative on Tar],
                           mode  = UnixMode(),
                           user  = UnixUser(0),
                           group = UnixGroup(0),
                           mtime = 0.bits.u32,
                           data  = Archive.Body() )

        val longFileB = Tar.Entry.File
                         ( path  = longPathB.as[Relative on Tar],
                           mode  = UnixMode(),
                           user  = UnixUser(0),
                           group = UnixGroup(0),
                           mtime = 0.bits.u32,
                           data  = Archive.Body() )

        test(m"long PAX path is readable by external tar"):
          listing(writeArchive(Tarfile(List(longFileA)), t"longpax.tar"))
        . check(_ == List(longPathA))

        test(m"long GNU 'L' path is readable by external tar"):
          listing(writeArchive(Tarfile(List(longFileB), LongNameFormat.Gnu), t"longgnu.tar"))
        . check(_ == List(longPathB))

        val longSymlink = Tar.Entry.Symlink
                           ( path   = ? / "link",
                             mode   = UnixMode(),
                             user   = UnixUser(0),
                             group  = UnixGroup(0),
                             mtime  = 0.bits.u32,
                             target = "t".repeat(150).nn.tt )

        test(m"long PAX linkpath is readable by external tar"):
          listing(writeArchive(Tarfile(List(longSymlink)), t"linkpax.tar"))
        . check(_ == List(t"link"))

        test(m"long GNU 'K' linkpath is readable by external tar"):
          listing(writeArchive(Tarfile(List(longSymlink), LongNameFormat.Gnu), t"linkgnu.tar"))
        . check(_ == List(t"link"))

    suite(m"Filesystem integration: archive[Tar] / extractTo"):
      import systems.javaBaseSystem
      import temporaryDirectories.systemTemporaryDirectory
      import filesystemOptions.preserveSymlinks
      import filesystemOptions.overwritePreexisting
      import filesystemOptions.createParents
      import filesystemOptions.deleteRecursively

      // `check`, not `assert`: an `assert` may be deferred to run after the loan has wiped the
      // scratch directory, and `check` always runs inline, within it.
      temporaryDirectory[Path on Local].open[Scratch](Read & Write): scratch ?=>
        def freshDir(): Path on Local =
          val d = scratch.stem / Uuid()(using capricious.Random.global).show
          d.create[Directory]()
          d

        test(m"single file round-trips through archive[Tar] / extractTo"):
          val source = freshDir()
          val sourceFile = source / "hello.txt"
          sourceFile.create[File]()
          sourceFile.open[File](Write): handle ?=> handle.write(t"hi there".in[Data])

          val tar = source.archive[Tar]()
          val dest = freshDir()
          tar.extractTo(dest)

          val readBackPath: Path on Local = dest / "hello.txt"
          val readBack = readBackPath.read[Data]
          readBack.utf8.s
        . check(_ == "hi there")

        test(m"directory hierarchy round-trips"):
          val source = freshDir()
          val sub = source / "sub"
          sub.create[Directory]()
          (sub / "a.txt").create[File]()
          (sub / "a.txt").open[File](Write) { handle ?=> handle.write(t"A".in[Data]) }
          (sub / "b.txt").create[File]()
          (sub / "b.txt").open[File](Write) { handle ?=> handle.write(t"B".in[Data]) }

          val tar = source.archive[Tar]()
          val dest = freshDir()
          tar.extractTo(dest)

          val aPath: Path on Local = dest / "sub" / "a.txt"
          val bPath: Path on Local = dest / "sub" / "b.txt"
          val a = aPath.read[Data]
          val b = bPath.read[Data]
          ( a.utf8.s,
            b.utf8.s )
        . check(_ == ("A", "B"))

        test(m"files sharing directories extract without directory entries"):
          def file(path: Text, content: Text): Tar.Entry.File =
            Tar.Entry.File
              ( path  = path.as[Relative on Tar],
                mode  = UnixMode(),
                user  = UnixUser(0),
                group = UnixGroup(0),
                mtime = 0.bits.u32,
                data  = Archive.Body(content.in[Data]) )

          val tar = Tarfile
                     ( List
                        ( file(t"deep/a.txt", t"A"),
                          file(t"deep/b.txt", t"B"),
                          file(t"deep/er/c.txt", t"C"),
                          file(t"deep/d.txt", t"D") ) )

          val dest = freshDir()
          tar.extractTo(dest)

          val deep: Path on Local = dest/"deep"
          val paths: List[Path on Local] =
            List(deep/"a.txt", deep/"b.txt", deep/"er"/"c.txt", deep/"d.txt")
          paths.map(_.read[Data].utf8)
        . check(_ == List(t"A", t"B", t"C", t"D"))

        test(m"symlink round-trips"):
          val source = freshDir()
          (source / "real.txt").create[File]()
          (source / "real.txt").open[File](Write) { handle ?=> handle.write(t"realdata".in[Data]) }
          (source / "real.txt").symlinkTo(source / "link.txt")

          val tar = source.archive[Tar]()
          val dest = freshDir()
          tar.extractTo(dest)

          jnf.Files.isSymbolicLink((dest / "link.txt").javaPath)
        . check(_ == true)

        def tree(): Path on Local =
          val source = freshDir()
          (source / "b.txt").create[File]()
          (source / "b.txt").open[File](Write) { handle ?=> handle.write(t"B".in[Data]) }
          (source / "a.txt").create[File]()
          (source / "a.txt").open[File](Write) { handle ?=> handle.write(t"A".in[Data]) }
          (source / "sub").create[Directory]()
          (source / "sub" / "c.txt").create[File]()
          (source / "sub" / "c.txt").open[File](Write) { handle ?=> handle.write(t"C".in[Data]) }
          source

        test(m"entries are archived in sorted pre-order"):
          tree().archive[Tar]().entries.map(_.entryName)
        . check(_ == List(t"a.txt", t"b.txt", t"sub/", t"sub/c.txt"))

        test(m"a dereferenced symlink archives its target's contents"):
          import filesystemOptions.dereferenceSymlinks
          val source = freshDir()
          (source / "real.txt").create[File]()
          (source / "real.txt").open[File](Write) { handle ?=> handle.write(t"realdata".in[Data]) }
          (source / "real.txt").symlinkTo(source / "link.txt")

          source.archive[Tar]().entries.map:
            case file: Tar.Entry.File => (file.entryName, file.data.memoize.utf8)
            case other                => (other.entryName, t"")
        . check(_ == List((t"link.txt", t"realdata"), (t"real.txt", t"realdata")))

        test(m"a preserved symlink archives as a Symlink entry with its target"):
          val source = freshDir()
          (source / "real.txt").create[File]()
          (source / "real.txt").symlinkTo(source / "link.txt")

          val target = (source / "real.txt").encode

          source.archive[Tar]().entries.map:
            case link: Tar.Entry.Symlink => (link.entryName, link.target == target)
            case other                   => (other.entryName, false)
        . check(_ == List((t"link.txt", true), (t"real.txt", false)))

        test(m"the Owner flag replaces the recorded user and group"):
          tree().archive[Tar](Archive.Flag.Owner(UnixUser(1000), UnixGroup(2000))).entries.map:
            case file: Tar.Entry.File => (file.user.value, file.group.value)
            case dir: Tar.Entry.Directory => (dir.user.value, dir.group.value)
            case _ => (-1, -1)
          . to[Set]
        . check(_ == Set((1000, 2000)))

        test(m"the Mtime flag replaces every recorded timestamp"):
          tree().archive[Tar](Archive.Flag.Mtime(1234567L)).entries.map:
            case file: Tar.Entry.File => file.mtime.long
            case dir: Tar.Entry.Directory => dir.mtime.long
            case _ => -1L
          . to[Set]
        . check(_ == Set(1234567L))

        test(m"a LongNameFormat flag selects the long-name convention"):
          tree().archive[Tar](LongNameFormat.Gnu).longNameFormat
        . check(_ == LongNameFormat.Gnu)

        test(m"archive[Ar] flattens the tree to slash-joined member names"):
          tree().archive[Ar]().entries.map(_.name)
        . check(_ == List(t"a.txt", t"b.txt", t"sub/c.txt"))

        test(m"archive[Ar] records the whole st_mode, type bits included"):
          tree().archive[Ar]().entries.map(_.mode & 61440).to[Set]
        . check(_ == Set(32768))

        test(m"archive[Ar] member contents are the files' bytes"):
          tree().archive[Ar]().entries.map(_.data.memoize.utf8)
        . check(_ == List(t"A", t"B", t"C"))

    suite(m"Compression: tar.gzip round-trip"):
      val tar = Tarfile(List(helloFile, emptyDir))

      test(m"gzip round-trips through Tarfile.fromGzip"):
        Tarfile.read(tar.gzip.decompress[Gzip]).map(_.entryName).to[List]
      . assert(_ == List(t"hello.txt", t"data/"))

      test(m"zlib round-trips through Tarfile.fromZlib"):
        Tarfile.read(tar.zlib.decompress[Zlib]).map(_.entryName).to[List]
      . assert(_ == List(t"hello.txt", t"data/"))

      test(m"deflate round-trips through Tarfile.fromDeflate"):
        Tarfile.read(tar.deflate.decompress[Deflate]).map(_.entryName).to[List]
      . assert(_ == List(t"hello.txt", t"data/"))

      test(m"gzipped stream is shorter than uncompressed (for small archive)"):
        val raw = tar.source[Data].chain.map(_.length).fold(0)(_ + _)
        val compressed = tar.gzip.chain.map(_.length).fold(0)(_ + _)
        compressed < raw
      . assert(_ == true)

    suite(m"Scoped opening"):
      import systems.javaBaseSystem
      import temporaryDirectories.systemTemporaryDirectory
      import filesystemOptions.overwritePreexisting
      import filesystemOptions.deleteRecursively

      val tar = Tarfile(List(helloFile, emptyDir))

      test(m"in-memory data opens as Tar"):
        tar.source[Data].memoize.open[Tar]():
          bitumen.tar.entries.to[List].map(_.entryName)
      . assert(_ == List(t"hello.txt", t"data/"))

      test(m"gzipped data opens as Tar with the Gzip flag"):
        tar.gzip.memoize.open[Tar](Tar.Flag.Gzip):
          bitumen.tar.entries.to[List].map(_.entryName)
      . assert(_ == List(t"hello.txt", t"data/"))

      test(m"an archive file opens as Tar"):
        temporaryDirectory[Path on Local].open[Scratch](Read & Write): scratch ?=>
          val path: Path on Local = scratch.stem / "scoped.tar"
          path.open[File](Write, OpenFlag.Create) { handle ?=> handle.write(tar) }

          path.open[Tar]():
            bitumen.tar.entries.to[List].map(_.entryName)
      . assert(_ == List(t"hello.txt", t"data/"))

      test(m"opening for writing is refused"):
        import errorDiagnostics.emptyDiagnostics
        capture[Tar.Error](tar.source[Data].memoize.open[Tar](Write) { () })
        . reason
      . assert(_ == Tar.Error.Reason.WriteUnsupported)

    suite(m"Creating archives"):
      import systems.javaBaseSystem
      import temporaryDirectories.systemTemporaryDirectory
      import filesystemOptions.overwritePreexisting
      import filesystemOptions.deleteRecursively

      // `check`, not `assert`: an `assert` may be deferred to run after the loan has wiped the
      // scratch directory, and `check` always runs inline, within it.
      temporaryDirectory[Path on Local].open[Scratch](Read & Write): scratch ?=>
        val createDir: Path on Local = scratch.stem

        test(m"A created archive round-trips through open"):
          val target: Path on Local = createDir / "made.tar"

          // [by-name-receiver] create lambda shares ambient tactic with receiver
          scala.caps.unsafe.unsafeAssumeSeparate:
           target.create[Tar](): builder ?=>
            builder.insert(? / "hello.txt", t"hello".in[Data])

          target.open[Tar]():
            bitumen.tar.entries.to[List].map(_.entryName)
        . check(_ == List(t"hello.txt"))

        test(m"A gzip-compressed creation round-trips with the Gzip flag"):
          val target: Path on Local = createDir / "made.tar.gz"

          target.create[Tar](Tar.Flag.Gzip): builder ?=>
            builder.insert(? / "data.txt", t"payload".in[Data])

          target.open[Tar](Tar.Flag.Gzip):
            bitumen.tar.entries.to[List].map(_.entryName)
        . check(_ == List(t"data.txt"))

        test(m"A scoped entry writer streams an unknown-length body"):
          val target: Path on Local = createDir / "streamed.tar"

          // [by-name-receiver] create lambda shares ambient tactic with receiver
          scala.caps.unsafe.unsafeAssumeSeparate:
           target.create[Tar](): builder ?=>
            builder.file(? / "chunks.bin"): entry ?=>
              for i <- 1 to 5 do entry.put(Array.fill[Byte](1000)(i.toByte))

          target.open[Tar]():
            bitumen.tar.entries.to[List].head match
              case f: Tar.Entry.File => f.data.size
              case _                 => 0
        . check(_ == 5000)

        test(m"scoped and whole entries interleave in order"):
          val target: Path on Local = createDir / "mixed.tar"

          // [by-name-receiver] create lambda shares ambient tactic with receiver
          scala.caps.unsafe.unsafeAssumeSeparate:
           target.create[Tar](): builder ?=>
            builder.insert(? / "first.txt", t"one".in[Data])
            builder.file(? / "second.bin"): entry ?=>
              entry.put(t"two".in[Data])
            builder.insert(? / "third.txt", t"three".in[Data])

          target.open[Tar]():
            bitumen.tar.entries.to[List].map(_.entryName)
        . check(_ == List(t"first.txt", t"second.bin", t"third.txt"))

        test(m"a scoped entry writer buffers under compression"):
          val target: Path on Local = createDir / "streamed.tar.gz"

          target.create[Tar](Tar.Flag.Gzip): builder ?=>
            builder.file(? / "z.bin"): entry ?=>
              entry.put(t"zipped".in[Data])

          target.open[Tar](Tar.Flag.Gzip):
            bitumen.tar.entries.to[List].head match
              case f: Tar.Entry.File => f.data.memoize.ascii.s
              case _                 => ""
        . check(_ == "zipped")

        test(m"An exception escaping the creation scope leaves nothing behind"):
          import errorDiagnostics.emptyDiagnostics
          val target: Path on Local = createDir / "doomed.tar"

          capture[Tar.Error]:
            // [by-name-receiver] create lambda shares ambient tactic with receiver
            scala.caps.unsafe.unsafeAssumeSeparate:
             target.create[Tar](): builder ?=>
              builder.insert(? / "x", t"data".in[Data])
              abort(Tar.Error(Tar.Error.Reason.WriteUnsupported))

          target.existent()
        . check(_ == false)

    suite(m"GNU sparse: round-trip a simple sparse file"):
      val sparseEntry = Tar.Entry.Sparse
                         ( path     = ? / "sparse.bin",
                           mode     = UnixMode(),
                           user     = UnixUser(0),
                           group    = UnixGroup(0),
                           mtime    = 0.bits.u32,
                           realSize = 10000L,
                           segments = List
                                       ( SparseSegment(0L, 100L),
                                         SparseSegment(5000L, 200L) ),
                           data     = Archive.Body(Array.fill[Byte](300)('X'.toByte)) )

      val bytes = Tarfile(List(sparseEntry)).source[Data].chain
      val blocks = bytes.to[List].stdlib

      test(m"header type flag is 'S'"):
        blocks.head.sized[512].let(_(156.z).toChar)
      . assert(_ == 'S')

      test(m"realsize is recorded at offset 483-494"):
        val realSize = blocks.head.segment(483.z till 494.z).ascii.s
        java.lang.Long.parseLong(realSize.trim.nn, 8)
      . assert(_ == 10000L)

      test(m"first sparse segment offset+length recorded at 386-409"):
        val ofs = blocks.head.segment(386.z till 397.z).ascii.s
        val len = blocks.head.segment(398.z till 409.z).ascii.s
        ( java.lang.Long.parseLong(ofs.trim.nn, 8),
          java.lang.Long.parseLong(len.trim.nn, 8) )
      . assert(_ == (0L, 100L))

      test(m"second sparse segment offset+length recorded at 410-433"):
        val ofs = blocks.head.segment(410.z till 421.z).ascii.s
        val len = blocks.head.segment(422.z till 433.z).ascii.s
        ( java.lang.Long.parseLong(ofs.trim.nn, 8),
          java.lang.Long.parseLong(len.trim.nn, 8) )
      . assert(_ == (5000L, 200L))

      test(m"isExtended byte is 0 (fewer than 4 segments)"):
        blocks.head.sized[512].let(_(482.z).toInt)
      . assert(_ == 0)

      val entries = Tarfile.read(Stream(bytes)).to[List].stdlib

      test(m"reader recovers a Sparse entry"):
        entries.head.isInstanceOf[Tar.Entry.Sparse]
      . assert(_ == true)

      test(m"reader recovers the real size"):
        entries.head match
          case sp: Tar.Entry.Sparse => sp.realSize
          case _                   => 0L
      . assert(_ == 10000L)

      test(m"reader recovers all segments"):
        entries.head match
          case sp: Tar.Entry.Sparse => sp.segments
          case _                   => Nil
      . assert(_ == List(SparseSegment(0L, 100L), SparseSegment(5000L, 200L)))

    suite(m"GNU sparse: more than 4 segments triggers extension blocks"):
      val manySegments = (0 until 10).toList.map: i =>
        SparseSegment((i*1000L), 50L)

      val sparseEntry = Tar.Entry.Sparse
                         ( path     = ? / "bigsparse.bin",
                           mode     = UnixMode(),
                           user     = UnixUser(0),
                           group    = UnixGroup(0),
                           mtime    = 0.bits.u32,
                           realSize = 10000L,
                           segments = List.from(manySegments),
                           data     = Archive.Body(Array.fill[Byte](500)('X'.toByte)) )

      val bytes = Tarfile(List(sparseEntry)).source[Data].chain
      val blocks = bytes.to[List].stdlib

      test(m"header isExtended byte is 1"):
        blocks.head.sized[512].let(_(482.z).toInt)
      . assert(_ == 1)

      test(m"extension block (block 1) is emitted before data"):
        blocks(1).sized[512].let(_(0.z).toChar)
      . assert(_ == '0') // first segment's offset starts with '0' octal

      test(m"reader recovers all 10 segments"):
        Tarfile.read(Stream(bytes)).to[List].stdlib.head match
          case sp: Tar.Entry.Sparse => sp.segments.size
          case _                   => 0
      . assert(_ == 10)

    // The `ar` reader and writer, the container of `.deb` packages and `.a` static libraries.
    def arBytes(text: Text): Data = text.in[Data]

    def arArchive(entries: List[Ar.Entry]): Data = Arfile(entries).source[Data].memoize

    def arEntry(name: Text, content: Text): Ar.Entry =
      Ar.Entry(name, Archive.Body(arBytes(content)), 1716989111L, UnixUser(0), UnixGroup(0), 33188)

    suite(m"AR: header fields"):
      import errorDiagnostics.emptyDiagnostics

      test(m"decimal field with trailing spaces decodes"):
        Ar.Header.decodeDecimal(arBytes(t"1716989111  "), t"mtime")
      . assert(_ == 1716989111L)

      test(m"an entirely blank field decodes as zero"):
        Ar.Header.decodeDecimal(arBytes(t"      "), t"uid")
      . assert(_ == 0L)

      test(m"mode is octal, not decimal"):
        Ar.Header.decodeOctal(arBytes(t"100644  "), t"mode")
      . assert(_ == 33188L)

      // Compared by shape, not equality: the reason carries the offending `Data`, which is an
      // array and so compares by reference.
      test(m"a non-numeric field raises"):
        capture[Ar.Error](Ar.Header.decodeDecimal(arBytes(t"12x4  "), t"size")).reason
      . assert(_.isInstanceOf[Ar.Error.Reason.BadDecimal])

      test(m"a digit resuming after padding raises"):
        capture[Ar.Error](Ar.Header.decodeDecimal(arBytes(t"12 4  "), t"size")).reason
      . assert(_.isInstanceOf[Ar.Error.Reason.BadDecimal])

      test(m"trailing name padding is stripped but the SysV slash is kept"):
        Ar.Header.decodeName(arBytes(t"SAX.o/          "))
      . assert(_ == t"SAX.o/")

      test(m"a formatted header is sixty bytes ending in the terminator"):
        val header = Ar.Header.format(t"a.txt/", 1716989111L, 0, 0, 33188, 3L)
        (header.length, header.segment((58).z till (60).z).utf8)
      . assert(_ == (60, t"`\n"))

      test(m"a formatted header lays its fields out left-aligned"):
        Ar.Header.format(t"a.txt/", 1716989111L, 0, 0, 33188, 3L).utf8
      . assert(_ == t"a.txt/          1716989111  0     0     100644  3         `\n")

    suite(m"AR: round-tripping"):
      test(m"an archive begins with the ar magic"):
        arArchive(List(arEntry(t"hello.txt", t"hello"))).segment((0).z till (8).z).utf8
      . assert(_ == t"!<arch>\n")

      test(m"a single member round-trips its name"):
        Arfile.read(arArchive(List(arEntry(t"hello.txt", t"hello"))).source[Data]).to[List]
        . map(_.name)
      . assert(_ == List(t"hello.txt"))

      test(m"a single member round-trips its body"):
        Arfile.read(arArchive(List(arEntry(t"hello.txt", t"hello"))).source[Data]).to[List]
        . map(_.data.memoize.utf8)
      . assert(_ == List(t"hello"))

      test(m"member metadata round-trips"):
        val read = Arfile.read(arArchive(List(arEntry(t"a.txt", t"xy"))).source[Data]).to[List].stdlib.head
        (read.mtime, read.user, read.group, read.mode)
      . assert(_ == (1716989111L, UnixUser(0), UnixGroup(0), 33188))

      test(m"several members round-trip in order"):
        val original =
          List(arEntry(t"a.txt", t"aaa"), arEntry(t"b.txt", t"bb"), arEntry(t"c.txt", t"c"))

        Arfile.read(arArchive(original).source[Data]).to[List].map(_.name)
      . assert(_ == List(t"a.txt", t"b.txt", t"c.txt"))

      test(m"an odd-sized member is padded so the next header is even-aligned"):
        // "aaa" is three bytes, so a pad byte must follow: 8 magic + 60 + 4 + 60 + 2 = 134.
        arArchive(List(arEntry(t"a.txt", t"aaa"), arEntry(t"b.txt", t"bb"))).length
      . assert(_ == 134)

      test(m"re-serialising a parsed archive reproduces the original bytes"):
        val original = arArchive(List(arEntry(t"a.txt", t"aaa"), arEntry(t"b.txt", t"bb")))
        Arfile.from(original.source[Data]).source[Data].memoize.to[List]
      . assert(_ == arArchive(List(arEntry(t"a.txt", t"aaa"), arEntry(t"b.txt", t"bb"))).to[List])

    suite(m"AR: chunk boundaries"):
      // The reader pulls off a shared cursor, so a chunking that splits headers and bodies at
      // arbitrary points must be absorbed rather than merely tolerated at the edges.
      val original = arArchive(List(arEntry(t"a.txt", t"aaa"), arEntry(t"bee.txt", t"bbbb")))

      for size <- List(1, 3, 7, 64) do
        test(m"members parse when the stream arrives in chunks of $size"):
          Arfile.read(Stream(original.batched(size).to[Chain])).to[List]
          . map(_.name)
        . assert(_ == List(t"a.txt", t"bee.txt"))

        test(m"bodies survive chunking by $size"):
          Arfile.read(Stream(original.batched(size).to[Chain])).to[List]
          . map(_.data.memoize.utf8)
        . assert(_ == List(t"aaa", t"bbbb"))

    suite(m"AR: malformed archives"):
      import errorDiagnostics.emptyDiagnostics

      test(m"a stream without the magic raises BadMagic"):
        capture[Ar.Error](Arfile.read(arBytes(t"not an archive!!").source[Data]).to[List].stdlib).reason
      . assert(_.isInstanceOf[Ar.Error.Reason.BadMagic])

      test(m"a truncated header raises TruncatedStream"):
        val original = arArchive(List(arEntry(t"a.txt", t"aaa")))
        val short = original.segment((0).z till (40).z)
        capture[Ar.Error](Arfile.read(short.source[Data]).to[List].stdlib).reason
      . assert(_.isInstanceOf[Ar.Error.Reason.TruncatedStream])

      test(m"a truncated body raises TruncatedStream"):
        val original = arArchive(List(arEntry(t"a.txt", t"aaaaaaaa")))
        val short = original.segment((0).z till (original.length - 4).z)
        capture[Ar.Error](Arfile.read(short.source[Data]).to[List].stdlib.map(_.data.memoize)).reason
      . assert(_.isInstanceOf[Ar.Error.Reason.TruncatedStream])

      test(m"a corrupt header terminator raises BadTerminator"):
        val original = arArchive(List(arEntry(t"a.txt", t"aaa")))
        val corrupt = original.define((8 + 58).z, 'X'.toByte)
        capture[Ar.Error](Arfile.read(corrupt.source[Data]).to[List].stdlib).reason
      . assert(_.isInstanceOf[Ar.Error.Reason.BadTerminator])

    suite(m"AR: GNU extensions"):
      import errorDiagnostics.emptyDiagnostics

      // A name longer than fifteen characters is held in a `//` member and referred to by byte
      // offset. The table's own header leaves mtime, uid, gid and mode blank, which is why a
      // parsed entry keeps its verbatim header rather than reformatting one.
      val table: Data = arBytes(t"parserInternals.o/\nxmlschemastypes.o/\n")

      val gnu: Data =
        val nameTable =
          Ar.Entry(t"//", t"//", 0L, UnixUser(0), UnixGroup(0), 0, Archive.Body(table))

        val first =
          Ar.Entry(t"parserInternals.o", t"/0", 1L, UnixUser(0), UnixGroup(0), 33188,
            Archive.Body(arBytes(t"aa")))

        val second =
          Ar.Entry(t"xmlschemastypes.o", t"/19", 1L, UnixUser(0), UnixGroup(0), 33188,
            Archive.Body(arBytes(t"bb")))

        arArchive(List(nameTable, first, second))

      test(m"long names resolve through the name table"):
        Arfile.read(gnu.source[Data]).to[List].filter(_.role == Ar.Role.Regular).map(_.name)
      . assert(_ == List(t"parserInternals.o", t"xmlschemastypes.o"))

      test(m"the name table member is recognised by role"):
        Arfile.read(gnu.source[Data]).to[List].map(_.role)
      . assert(_ == List(Ar.Role.NameTable, Ar.Role.Regular, Ar.Role.Regular))

      test(m"the 64-bit symbol table is a symbol table, not a long-name reference"):
        val symbols =
          Ar.Entry(t"/SYM64/", t"/SYM64/", 0L, UnixUser(0), UnixGroup(0), 0,
            Archive.Body(arBytes(t"xy")))

        Arfile.read(arArchive(List(symbols)).source[Data]).to[List].map(_.role)
      . assert(_ == List(Ar.Role.SymbolTable))

      test(m"an unresolvable long-name reference raises"):
        val orphan =
          Ar.Entry(t"whatever", t"/7", 1L, UnixUser(0), UnixGroup(0), 33188,
            Archive.Body(arBytes(t"zz")))

        capture[Ar.Error](Arfile.read(arArchive(List(orphan)).source[Data]).to[List].stdlib).reason
      . assert(_.isInstanceOf[Ar.Error.Reason.BadLongNameRef])

      test(m"the BSD length-prefixed name form is rejected as unsupported"):
        val bsd =
          Ar.Entry(t"whatever", t"#1/9", 1L, UnixUser(0), UnixGroup(0), 33188,
            Archive.Body(arBytes(t"zz")))

        capture[Ar.Error](Arfile.read(arArchive(List(bsd)).source[Data]).to[List].stdlib).reason
      . assert(_.isInstanceOf[Ar.Error.Reason.UnsupportedNameFormat])

    suite(m"AR: scoped opening"):
      import systems.javaBaseSystem
      import temporaryDirectories.systemTemporaryDirectory
      import filesystemOptions.overwritePreexisting
      import filesystemOptions.deleteRecursively

      val deb = Arfile(List(arEntry(t"debian-binary", t"2.0\n"), arEntry(t"control.tar", t"cc")))

      test(m"in-memory data opens as Ar"):
        deb.source[Data].memoize.open[Ar]():
          bitumen.ar.entries.to[List].map(_.name)
      . assert(_ == List(t"debian-binary", t"control.tar"))

      test(m"an archive file opens as Ar"):
        temporaryDirectory[Path on Local].open[Scratch](Read & Write): scratch ?=>
          val path: Path on Local = scratch.stem / "scoped.deb"
          path.open[File](Write, OpenFlag.Create) { handle ?=> handle.write(deb) }

          path.open[Ar]():
            bitumen.ar.entries.to[List].map(_.name)
      . assert(_ == List(t"debian-binary", t"control.tar"))

      test(m"opening for writing is refused"):
        import errorDiagnostics.emptyDiagnostics
        capture[Ar.Error](deb.source[Data].memoize.open[Ar](Write) { () }).reason
      . assert(_ == Ar.Error.Reason.WriteUnsupported)
