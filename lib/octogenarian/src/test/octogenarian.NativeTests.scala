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
package octogenarian

import soundness.*

import systems.javaBaseSystem
import temporaryDirectories.systemTemporaryDirectory
import workingDirectories.javaBaseWorkingDirectory
import environments.javaBaseEnvironment
import logging.silentLogging
import internetAccess.online

import strategies.throwUnsafely
import codepages.utf8Codepage
import errorDiagnostics.stackTracesDiagnostics

import filesystemOptions.overwritePreexisting
import filesystemOptions.createParents

import gitBackends.soundnessGit

import proscenium.dysasymptotics.linearSize
import providers.javaBaseProvider
import cloaks.heapCloak
import socketBackends.javaBaseSockets

import java.nio.file as jnf
import dissonance.Diff.Par

// The native backend, checked against repositories the real `git` builds: every read must agree
// with git's own answer, and every write must be one git accepts.
object NativeTests extends Suite("git-native", m"Octogenarian native backend"):
  def run(): Unit =

    val scratch: Path on Local =
      val path = java.nio.file.Path.of(temporaryDirectory[Path on Local].encode).nn
      Universal.toString(path.toRealPath().nn).as[Path on Local]

    def freshDir(): Path on Local =
      val dir = scratch / Uuid()(using capricious.Random.global).show
      dir.create[Directory]()
      dir

    // A repository made entirely by git, with a stable identity.
    def gitRepo(): Path on Local =
      val dir = freshDir()
      sh"git -C $dir init -q -b main".exec[Exit]()
      sh"git -C $dir config user.email octogenarian@test.local".exec[Exit]()
      sh"git -C $dir config user.name Octogenarian".exec[Exit]()
      sh"git -C $dir config commit.gpgsign false".exec[Exit]()
      sh"git -C $dir config tag.gpgsign false".exec[Exit]()
      dir

    def gitCommit(dir: Path on Local, name: Text, content: Text, message: Text): Git.Hash =
      val file = dir / name
      if !file.existent() then file.create[File]()
      file.open[File](Write) { handle ?=> handle.write(Chain(content.in[Data])) }
      sh"git -C $dir add $name".exec[Exit]()
      sh"git -C $dir commit -q -m $message".exec[Exit]()
      Git.Hash.unsafe(sh"git -C $dir rev-parse HEAD".exec[Text]().trim)

    // git's output without its trailing newline; leading spaces (as in porcelain status) are kept.
    def gitOut(dir: Path on Local, arguments: Text*): Text =
      val output = Command(("git" :: "-C" :: dir.encode :: arguments)*).exec[Text]()
      if output.ends("\n") then output.skip(1, Rtl) else output

    suite(m"Opening"):

      test(m"a repository git made opens as a worktree with the right directories"):
        val dir = gitRepo()
        dir.open[Git.Worktree]() { worktree ?=> (worktree.gitDir == dir / ".git", worktree.stem == dir) }
      .assert(_ == ((true, true)))

      test(m"a directory which is not a repository cannot be opened"):
        val dir = freshDir()
        capture[Git.Error](dir.open[Git.Repo]() { repo ?=> () }).reason == Git.Error.Reason.NoRepository(dir.encode)
      .assert(_ == true)

      test(m"a natively-initialized repository is one git recognises"):
        val dir = freshDir()
        Git.init(dir, initialBranch = Git.Branch("main"))
        gitOut(dir, "rev-parse", "--is-inside-work-tree")
      .assert(_ == "true")

      test(m"a natively-initialized bare repository is bare to git"):
        val dir = freshDir()
        Git.init(dir, bare = true)
        gitOut(dir, "rev-parse", "--is-bare-repository")
      .assert(_ == "true")

    suite(m"Reading refs and history"):

      test(m"HEAD of a fresh repository is an unborn main"):
        val dir = gitRepo()
        dir.open[Git.Worktree]() { worktree ?=> worktree.head().value }
      .assert(_ == Git.Head.Attached(Git.Branch("main"), Unset))

      test(m"HEAD resolves to the commit git made"):
        val dir = gitRepo()
        val hash = gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Worktree]() { worktree ?=> worktree.head().value == Git.Head.Attached(Git.Branch("main"), hash) }
      .assert(_ == true)

      test(m"the log matches git log"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "b", "b\n", "second")
        gitCommit(dir, "c", "c\n", "third")
        val expected = gitOut(dir, "log", "--format=%H").cut("\n")
        dir.open[Git.Worktree]() { worktree ?=> worktree.log().value.map(_.commit.text) == expected }
      .assert(_ == true)

      test(m"a parsed commit carries git's author and message"):
        val dir = gitRepo()
        val hash = gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Worktree](): worktree ?=>
          val commit = worktree.commitAt(hash)
          (commit.author.identity, commit.message)
      .assert(_ == ((Git.Identity("Octogenarian", "octogenarian@test.local"), "first")))

      test(m"objects in a packed repository are read through the pack"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "a", "a\nb\n", "second")
        gitCommit(dir, "a", "a\nb\nc\n", "third")
        sh"git -C $dir repack -adf -q".exec[Exit]()
        sh"git -C $dir prune-packed -q".exec[Exit]()
        val expected = gitOut(dir, "log", "--format=%H").cut("\n")
        dir.open[Git.Worktree]() { worktree ?=> worktree.log().value.map(_.commit.text) == expected }
      .assert(_ == true)

      test(m"a delta-compressed blob reads back whole"):
        val dir = gitRepo()
        val big = List.range(0, 200).map { n => t"line $n" }.join("\n")
        gitCommit(dir, "a", big, "first")
        gitCommit(dir, "a", t"$big\nmore", "second")
        sh"git -C $dir repack -adf -q --window=50 --depth=50".exec[Exit]()
        sh"git -C $dir prune-packed -q".exec[Exit]()
        val blob = Git.Hash.unsafe(gitOut(dir, "rev-parse", "HEAD:a"))
        dir.open[Git.Worktree]() { worktree ?=> Objects.text(worktree.blobAt(blob)) }
      .assert(_ == t"${List.range(0, 200).map { n => t"line $n" }.join("\n")}\nmore")

      test(m"a pack which replaces one already read is read in its turn"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "a", "a\nb\n", "second")
        sh"git -C $dir repack -adf -q".exec[Exit]()
        sh"git -C $dir prune-packed -q".exec[Exit]()
        val before = gitOut(dir, "log", "--format=%H").cut("\n")
        val earlier = dir.open[Git.Worktree]() { worktree ?=> worktree.log().value.map(_.commit.text) }
        gitCommit(dir, "a", "a\nb\nc\n", "third")
        sh"git -C $dir repack -adf -q".exec[Exit]()
        sh"git -C $dir prune-packed -q".exec[Exit]()
        val after = gitOut(dir, "log", "--format=%H").cut("\n")
        val later = dir.open[Git.Worktree]() { worktree ?=> worktree.log().value.map(_.commit.text) }
        (earlier == before, later == after)
      .assert(_ == ((true, true)))

      test(m"a pack entry ends where the next entry in the pack begins"):
        val dir = gitRepo()
        val big = List.range(0, 200).map { n => t"line $n" }.join("\n")
        gitCommit(dir, "a", big, "first")
        gitCommit(dir, "b", "b\n", "second")
        gitCommit(dir, "a", t"$big\nmore", "third")
        sh"git -C $dir repack -adf -q".exec[Exit]()
        val directory = dir / ".git" / "objects" / "pack"

        // The least offset above each entry's own, found by looking at every one of them.
        def least(remaining: List[Long], offset: Long, best: Long): Long = remaining match
          case candidate :: rest =>
            least(rest, offset, if candidate > offset && candidate < best then candidate else best)

          case _ =>
            best

        directory.children.to[List].filter(_.name.ends(".idx")).map: path =>
          val index = Packfile.loadIndex(path.read[Data])
          val pack = Refstore.descend(directory, List(t"${path.name.skip(4, Rtl)}.pack"))
          val size = pack.read[Data].length.toLong
          val offsets = index.entries.map(_(1))

          index.count > 6
          && offsets.map(index.end(_, size)) == offsets.map(least(offsets, _, size - 20))
      .assert(_ == List(true))

      test(m"HEAD~1 resolves as git resolves it"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "b", "b\n", "second")
        dir.open[Git.Worktree]() { worktree ?=> worktree.resolve(Git.Revision.head(1)).value == first }
      .assert(_ == true)

      test(m"an abbreviated hash resolves"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Worktree]() { worktree ?=> worktree.resolve(Git.Revision.unsafe(first.text.keep(8))).value == first }
      .assert(_ == true)

      test(m"a tag resolves and peels to its commit"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        sh"git -C $dir tag -a v1 -m release".exec[Exit]()
        dir.open[Git.Worktree]() { worktree ?=> worktree.tags().value == Map(Git.Tag("v1") -> first) }
      .assert(_ == true)

      test(m"packed refs are listed with loose ones"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        sh"git -C $dir branch packed".exec[Exit]()
        sh"git -C $dir pack-refs --all".exec[Exit]()
        sh"git -C $dir branch loose".exec[Exit]()
        dir.open[Git.Worktree]() { worktree ?=> worktree.branches().value.keys.to[Set] }
      .assert(_ == Set(Git.Branch("main"), Git.Branch("packed"), Git.Branch("loose")))

      test(m"the reflog agrees with git"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "b", "b\n", "second")
        val expected = gitOut(dir, "reflog", "show", "--format=%H").cut("\n")
        dir.open[Git.Worktree]() { worktree ?=> worktree.reflog().value.map(_.hash.text) == expected }
      .assert(_ == true)

      test(m"merge-base agrees with git"):
        val dir = gitRepo()
        val base = gitCommit(dir, "a", "a\n", "base")
        sh"git -C $dir checkout -q -b feature".exec[Exit]()
        val feature = gitCommit(dir, "b", "b\n", "feature")
        sh"git -C $dir checkout -q main".exec[Exit]()
        val main = gitCommit(dir, "c", "c\n", "main")
        dir.open[Git.Worktree]() { worktree ?=> (worktree.mergeBase(feature, main) == base, worktree.isAncestor(base, main), worktree.isAncestor(feature, main)) }
      .assert(_ == ((true, true, false)))

      test(m"ancestry and merge-base agree with git across merges and branches"):
        val dir = gitRepo()
        val base = gitCommit(dir, "a", "a\n", "base")
        sh"git -C $dir checkout -q -b feature".exec[Exit]()
        val feature = gitCommit(dir, "b", "b\n", "feature")
        sh"git -C $dir checkout -q main".exec[Exit]()
        val main = gitCommit(dir, "c", "c\n", "main")
        sh"git -C $dir merge -q --no-edit feature".exec[Exit]()
        val merged = Git.Hash.unsafe(gitOut(dir, "rev-parse", "HEAD"))
        val later = gitCommit(dir, "d", "d\n", "later")
        sh"git -C $dir checkout -q feature".exec[Exit]()
        val apart = gitCommit(dir, "e", "e\n", "apart")
        sh"git -C $dir checkout -q --orphan other".exec[Exit]()
        val alone = gitCommit(dir, "f", "f\n", "alone")
        val commits = List(base, feature, main, merged, later, apart, alone)

        val wrong = dir.open[Git.Worktree](): worktree ?=>
          commits.flatMap: upper =>
            commits.filter: lower =>
              val reached = gitOut(dir, "rev-list", lower.text).cut("\n").exists(_ == upper.text)
              val shared = safely(gitOut(dir, "merge-base", upper.text, lower.text)).or("")
              val found = worktree.mergeBase(upper, lower).let(_.text).or("")
              worktree.isAncestor(upper, lower) != reached || found != shared

            . map(upper.text -> _.text)

        wrong
      .assert(_ == Nil)

    suite(m"Writing refs"):

      test(m"a natively created branch is seen by git"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.makeBranch(Git.Branch("feature"), first) }
        gitOut(dir, "rev-parse", "refs/heads/feature") == first.text
      .assert(_ == true)

      test(m"a compare-and-swap against a moved ref fails with Moved"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Repo](Read & Write): repo ?=>
          val ref = Git.Refs.heads("other")
          repo.updateRef(ref, first, repo.ref(ref))
          val seen = repo.ref(ref)
          val second = gitCommit(dir, "b", "b\n", "second")
          sh"git -C $dir update-ref refs/heads/other ${second.text}".exec[Exit]()
          capture[Git.Error](repo.updateRef(ref, Unset, seen)).reason
          == Git.Error.Reason.Moved("refs/heads/other", first, second)
      .assert(_ == true)

      test(m"a ref update writes a reflog line git reads"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.makeBranch(Git.Branch("feature"), first) }
        gitOut(dir, "reflog", "show", "--format=%gs", "refs/heads/feature") == t"branch: Created from ${first.text}"
      .assert(_ == true)

      test(m"deleting a packed ref removes it from packed-refs"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        sh"git -C $dir branch packed".exec[Exit]()
        sh"git -C $dir pack-refs --all".exec[Exit]()
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.deleteBranch(Git.Branch("packed"), Stale(first)) }
        gitOut(dir, "branch", "--list", "packed")
      .assert(_ == "")

      test(m"a natively written lightweight tag is seen by git"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.makeTag(Git.Tag("v1"), first) }
        gitOut(dir, "rev-parse", "v1") == first.text
      .assert(_ == true)

      test(m"a natively written annotated tag passes git fsck and shows its message"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.annotatedTag(Git.Tag("v1"), first, "Release one") }
        (gitOut(dir, "fsck", "--strict"), gitOut(dir, "tag", "-l", "-n1", "v1").contains("Release one"))
      .assert(_ == (("", true)))

      test(m"a natively written object has the hash git computes"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        val hash = dir.open[Git.Repo](Read & Write) { repo ?=> repo.writeObject(Git.Object.Kind.Blob, "hello\n".in[Data]) }
        gitOut(dir, "cat-file", "-p", hash.text)
      .assert(_ == "hello")

      test(m"renaming the checked-out branch moves HEAD with it"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.renameBranch(Git.Branch("main"), Git.Branch("trunk"), Stale(first)) }
        gitOut(dir, "symbolic-ref", "HEAD")
      .assert(_ == "refs/heads/trunk")

    suite(m"Notes"):

      test(m"a note git wrote is read natively"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        sh"git -C $dir notes add -m annotation ${first.text}".exec[Exit]()
        dir.open[Git.Repo]() { repo ?=> repo.note(first).value }
      .assert(_ == "annotation")

      test(m"a note written natively is read by git"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.addNote(first, "native note", repo.ref(Git.Refs.defaultNotes)) }
        (gitOut(dir, "notes", "show", first.text), gitOut(dir, "fsck", "--strict"))
      .assert(_ == (("native note", "")))

      test(m"notes in a fanned-out tree are listed"):
        val dir = gitRepo()
        val hashes = List.range(0, 3).map { n => gitCommit(dir, t"f$n", t"$n\n", t"commit $n") }
        hashes.each { hash => sh"git -C $dir notes add -m note ${hash.text}".exec[Exit]() }
        dir.open[Git.Repo](): repo ?=>
          val keys = repo.notes().value.keys
          hashes.all(keys.has(_))
      .assert(_ == true)

    suite(m"Configuration"):

      test(m"git's configuration is read natively"):
        val dir = gitRepo()
        dir.open[Git.Repo]() { repo ?=> repo.config { config ?=> config.get[Text](Git.Config.Key.parse("user.name")).value } }
      .assert(_ == "Octogenarian")

      test(m"a natively written setting is read by git"):
        val dir = gitRepo()
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.configure { config ?=> config.set(Git.Config.Key.parse("octogenarian.answer"), 42) } }
        gitOut(dir, "config", "octogenarian.answer")
      .assert(_ == "42")

      test(m"a quoted value with a comment character round-trips"):
        val dir = gitRepo()
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.configure { config ?=> config.set(Git.Config.Key.parse("octogenarian.note"), "a # b") } }
        (gitOut(dir, "config", "octogenarian.note"), dir.open[Git.Repo]() { repo ?=> repo.config { config ?=> config.get[Text](Git.Config.Key.parse("octogenarian.note")).value } })
      .assert(_ == (("a # b", "a # b")))

      test(m"multiple values accumulate and unset-all clears them"):
        val dir = gitRepo()
        val key = Git.Config.Key.parse("octogenarian.many")
        dir.open[Git.Repo](Read & Write): repo ?=>
          repo.configure: config ?=>
            config.add(key, "one")
            config.add(key, "two")
        val listed = gitOut(dir, "config", "--get-all", "octogenarian.many").cut("\n")
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.configure { config ?=> config.unset(key, all = true) } }
        (listed, gitOut(dir, "config", "--get-all", "octogenarian.many"))
      .assert(_ == ((List("one", "two"), "")))

      test(m"remotes are read from the configuration"):
        val dir = gitRepo()
        sh"git -C $dir remote add origin git@example.com:globe/hamlet.git".exec[Exit]()
        dir.open[Git.Repo]() { repo ?=> repo.remotes().value }
      .assert(_ == List(Git.Remote("origin", "git@example.com:globe/hamlet.git")))

    suite(m"Working tree"):

      def write(dir: Path on Local, name: Text, content: Text): Unit =
        val file = dir / name
        if !file.existent() then file.create[File]()
        file.open[File](Write) { handle ?=> handle.write(Chain(content.in[Data])) }

      test(m"status agrees with git for added, modified, deleted and untracked files"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "b", "b\n", "second")
        write(dir, "a", "changed\n")
        sh"rm $dir/b".exec[Exit]()
        write(dir, "c", "c\n")
        sh"git -C $dir add c".exec[Exit]()
        write(dir, "d", "d\n")
        val expected = gitOut(dir, "status", "--porcelain=v1", "--untracked-files=all").cut("\n")

        dir.open[Git.Worktree](): worktree ?=>
          def code(status: Optional[Git.Status]): Text = status match
            case Git.Status.Updated   => "M"
            case Git.Status.Added     => "A"
            case Git.Status.Deleted   => "D"
            case Git.Status.Untracked => "?"
            case _                    => " "

          def render(line: Git.PathStatus[worktree.Plane]): Text =
            t"${code(line.index)}${code(line.worktree)} ${Operations.relative(line.path)}"

          worktree.status().value.map(render(_)) == expected
      .assert(_ == true)

      test(m"a native add and commit is a commit git fsck accepts and git log shows"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        write(dir, "b", "b\n")
        dir.open[Git.Worktree](Read & Write): worktree ?=>
          worktree.add(Operations.planePath(worktree, "b"))
          worktree.commit("second", worktree.head())
        (gitOut(dir, "fsck", "--strict"), gitOut(dir, "log", "--format=%s").cut("\n"), gitOut(dir, "status", "--porcelain"))
      .assert(_ == (("", List("second", "first"), "")))

      test(m"a native index is one git reads back identically"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        (dir / "sub").create[Directory]()
        write(dir / "sub", "b", "b\n")
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.add(Operations.planePath(worktree, "sub/b")) }
        gitOut(dir, "ls-files", "--stage").cut("\n").map(_.cut(" ").head)
      .assert(_ == List("100644", "100644"))

      test(m"rm removes the file and its index entry"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.rm(Operations.planePath(worktree, "a"))() }
        (gitOut(dir, "status", "--porcelain"), (dir / "a").existent())
      .assert(_ == (("D  a", false)))

      test(m"mv renames the file and git sees a rename"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.mv(Operations.planePath(worktree, "a"), Operations.planePath(worktree, "b")) }
        gitOut(dir, "status", "--porcelain")
      .assert(_ == "R  a -> b")

      test(m"restore discards a working change"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        write(dir, "a", "changed\n")
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.restore(Operations.planePath(worktree, "a"))() }
        gitOut(dir, "status", "--porcelain")
      .assert(_ == "")

      test(m"restore with staged unstages and keeps the file"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        write(dir, "a", "changed\n")
        sh"git -C $dir add a".exec[Exit]()
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.restore(Operations.planePath(worktree, "a"))(staged = true) }
        gitOut(dir, "status", "--porcelain")
      .assert(_ == " M a")

      // A working file a second older than the index is taken for unchanged if the entry holds
      // its stat data, so the entry must not, when the file is left as it is. The test above
      // passes regardless whenever both are written within the same second.
      test(m"restore with staged does not vouch for an older working file"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        write(dir, "a", "changed\n")
        sh"git -C $dir add a".exec[Exit]()
        Thread.sleep(1100)
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.restore(Operations.planePath(worktree, "a"))(staged = true) }
        gitOut(dir, "status", "--porcelain")
      .assert(_ == " M a")

      test(m"clean removes untracked files and reports them"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        write(dir, "junk", "x\n")
        val removed = dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.clean().map(Operations.relative(_)) }
        (removed, (dir / "junk").existent())
      .assert(_ == ((List("junk"), false)))

      test(m"reset --hard restores the tree as git would"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "b", "b\n", "second")
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.reset(Git.Reset.Mode.Hard, Git.Revision.head(1), worktree.head()) }
        (gitOut(dir, "status", "--porcelain"), (dir / "b").existent(), gitOut(dir, "log", "--format=%s"))
      .assert(_ == (("", false, "first")))

      test(m"reset --mixed keeps the file but unstages it"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "b", "b\n", "second")
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.reset(Git.Reset.Mode.Mixed, Git.Revision.head(1), worktree.head()) }
        gitOut(dir, "status", "--porcelain")
      .assert(_ == "?? b")

      test(m"switch creates a branch and checkout of main returns"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        dir.open[Git.Worktree](Read & Write): worktree ?=>
          worktree.switch(Git.Branch("feature"), worktree.head(), create = true)
          write(dir, "b", "b\n")
          worktree.add(Operations.planePath(worktree, "b"))
          worktree.commit("feature", worktree.head())
          worktree.switch(Git.Branch("main"), worktree.head())
        (gitOut(dir, "symbolic-ref", "HEAD"), (dir / "b").existent(), gitOut(dir, "status", "--porcelain"))
      .assert(_ == (("refs/heads/main", false, "")))

      test(m"checkout of a commit detaches HEAD and refuses to clobber changes"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "a", "a2\n", "second")
        write(dir, "a", "dirty\n")
        val refused = dir.open[Git.Worktree](Read & Write): worktree ?=>
          capture[Git.Error](worktree.checkout(first, worktree.head())).reason
        sh"git -C $dir checkout -q -- a".exec[Exit]()
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.checkout(first, worktree.head()) }
        (refused, gitOut(dir, "rev-parse", "HEAD") == first.text, gitOut(dir, "symbolic-ref", "-q", "HEAD"))
      .assert(_ == ((Git.Error.Reason.Dirty(List("a")), true, "")))

      test(m"diff reports hunks git would print"):
        val dir = gitRepo()
        gitCommit(dir, "a", "one\ntwo\nthree\nfour\nfive\n", "first")
        write(dir, "a", "one\ntwo\nTHREE\nfour\nfive\n")
        dir.open[Git.Worktree](): worktree ?=>
          val file = worktree.diff().value.head.or(abort(Git.Error(Git.Error.Reason.Unexpected)))
          val hunk = file.hunks.head.or(abort(Git.Error(Git.Error.Reason.Unexpected)))
          val changes = hunk.edits.filter(!_.isInstanceOf[Par[?]]).fold(0) { (n, _) => n + 1 }
          (file.status, hunk.oldStart, hunk.oldLines, hunk.newStart, hunk.newLines, changes)
      .assert(_ == ((Git.Delta.Status.Modified, 1, 5, 1, 5, 2)))

      test(m"diffBetween two commits matches the command-line parse of git diff"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "one\ntwo\nthree\n", "first")
        val second = gitCommit(dir, "a", "one\n2\nthree\nfour\n", "second")
        val expected = Git.Patch.parse(gitOut(dir, "diff", "--no-color", first.text, second.text).cut("\n"))
        dir.open[Git.Worktree]() { worktree ?=> worktree.diffBetween(first, second) == expected }
      .assert(_ == true)

    // What git sets on Windows, which has no executable bit the JDK can read and needs privilege
    // for a symbolic link (#2528): each behaviour is driven by the configuration, so it can be
    // checked on any host.
    suite(m"Filesystems without modes or links"):
      def write(dir: Path on Local, name: Text, content: Text): Unit =
        val file = dir / name
        if !file.existent() then file.create[File]()
        file.open[File](Write) { handle ?=> handle.write(Chain(content.in[Data])) }

      def executableRepo(): Path on Local =
        val dir = gitRepo()
        write(dir, "prologue", "echo chorus\n")
        sh"chmod +x $dir/prologue".exec[Exit]()
        sh"git -C $dir add prologue".exec[Exit]()
        sh"git -C $dir commit -q -m first".exec[Exit]()
        sh"chmod -x $dir/prologue".exec[Exit]()
        dir

      def changed(dir: Path on Local): Int =
        dir.open[Git.Worktree]() { worktree ?=> worktree.status().value.size }

      test(m"a cleared executable bit is a change where modes are kept"):
        changed(executableRepo())
      . assert(_ == 1)

      test(m"a cleared executable bit is no change without core.fileMode"):
        val dir = executableRepo()
        sh"git -C $dir config core.fileMode false".exec[Exit]()
        changed(dir)
      . assert(_ == 0)

      test(m"a new file is added as a regular file without core.fileMode"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        write(dir, "epilogue", "echo exeunt\n")
        sh"chmod +x $dir/epilogue".exec[Exit]()
        sh"git -C $dir config core.fileMode false".exec[Exit]()

        dir.open[Git.Worktree](Read & Write): worktree ?=>
          worktree.add(Operations.planePath(worktree, "epilogue"))

        gitOut(dir, "ls-files", "-s", "epilogue").keep(6)
      . assert(_ == "100644")

      test(m"a link is restored as a file holding its target without core.symlinks"):
        val dir = gitRepo()
        write(dir, "verona", "fair\n")
        sh"ln -s verona $dir/scene".exec[Exit]()
        sh"git -C $dir add verona scene".exec[Exit]()
        sh"git -C $dir commit -q -m first".exec[Exit]()
        sh"git -C $dir config core.symlinks false".exec[Exit]()
        sh"rm $dir/scene".exec[Exit]()

        dir.open[Git.Worktree](Read & Write): worktree ?=>
          worktree.restore(Operations.planePath(worktree, "scene"))()

        val scene = jnf.Path.of((dir / "scene").encode).nn
        (jnf.Files.isSymbolicLink(scene), String(jnf.Files.readAllBytes(scene)), changed(dir))
      . assert(_ == (false, "verona", 0))

      test(m"a native init records the modes and links the filesystem keeps"):
        val dir = freshDir()
        Git.init(dir, initialBranch = Git.Branch("main"))
        val config = String(jnf.Files.readAllBytes(jnf.Path.of((dir / ".git" / "config").encode)))
        (config.contains("filemode = true"), config.contains("symlinks"))
      . assert(_ == (true, false))

      test(m"a forward-slash drive path is not absolute off Windows"):
        Refstore.absolute("C:/Users/viola")
      . assert(_ == Unset)

      test(m"an absolute host path is absolute"):
        Refstore.absolute(scratch.encode)
      . assert(_ == scratch)

    suite(m"Merging and replaying"):

      def write(dir: Path on Local, name: Text, content: Text): Unit =
        val file = dir / name
        if !file.existent() then file.create[File]()
        file.open[File](Write) { handle ?=> handle.write(Chain(content.in[Data])) }

      def read(dir: Path on Local, name: Text): Text = Command("cat", (dir / name).encode).exec[Text]()

      // `main` and `feature` each with a commit beyond a common base; HEAD on `main`.
      def diverged(dir: Path on Local, base: Text, ours: Text, theirs: Text): Git.Hash =
        gitCommit(dir, "a", base, "base")
        sh"git -C $dir switch -q -c feature".exec[Exit]()
        val feature = gitCommit(dir, "a", theirs, "feature")
        sh"git -C $dir switch -q main".exec[Exit]()
        gitCommit(dir, "a", ours, "main work")
        feature

      def fsck(dir: Path on Local): Text = gitOut(dir, "fsck", "--strict", "--no-dangling")

      test(m"merge fast-forwards to the branch tip and leaves a clean tree"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "base")
        sh"git -C $dir switch -q -c feature".exec[Exit]()
        val feature = gitCommit(dir, "b", "b\n", "feature")
        sh"git -C $dir switch -q main".exec[Exit]()
        val outcome = dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.merge(Git.Branch("feature"), worktree.head()) }
        (outcome == Git.Merge.Outcome.FastForwarded(feature), gitOut(dir, "rev-parse", "HEAD") == feature.text, gitOut(dir, "status", "--porcelain"))
      .assert(_ == ((true, true, "")))

      test(m"a non-overlapping merge makes a commit git accepts with the content git would make"):
        val dir = gitRepo()
        diverged(dir, "one\ntwo\nthree\nfour\nfive\n", "ONE\ntwo\nthree\nfour\nfive\n", "one\ntwo\nthree\nfour\nFIVE\n")
        val outcome = dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.merge(Git.Branch("feature"), worktree.head()) }
        val parents = gitOut(dir, "log", "-1", "--format=%P").cut(" ").size

        ( outcome.isInstanceOf[Git.Merge.Outcome.Merged], parents, gitOut(dir, "show", "HEAD:a"),
          gitOut(dir, "log", "-1", "--format=%s"), fsck(dir), gitOut(dir, "status", "--porcelain") )
      .assert(_ == ((true, 2, "ONE\ntwo\nthree\nfour\nFIVE", "Merge branch 'feature'", "", "")))

      test(m"a conflicting merge leaves the file and the index stages git would leave"):
        val dir = gitRepo()
        diverged(dir, "base\n", "ours\n", "theirs\n")
        val twin = freshDir()
        sh"rm -rf $twin".exec[Exit]()
        sh"cp -R $dir $twin".exec[Exit]()
        sh"git -C $twin merge feature".exec[Exit]()
        val outcome = dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.merge(Git.Branch("feature"), worktree.head()) }

        ( outcome.isInstanceOf[Git.Merge.Outcome.Stopped], read(dir, "a") == read(twin, "a"),
          gitOut(dir, "ls-files", "--stage") == gitOut(twin, "ls-files", "--stage"),
          gitOut(dir, "status", "--porcelain"), gitOut(dir, "rev-parse", "MERGE_HEAD") == gitOut(twin, "rev-parse", "MERGE_HEAD") )
      .assert(_ == ((true, true, true, "UU a", true)))

      test(m"git itself can commit a merge the native backend stopped"):
        val dir = gitRepo()
        diverged(dir, "base\n", "ours\n", "theirs\n")
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.merge(Git.Branch("feature"), worktree.head()) }
        write(dir, "a", "resolved\n")
        sh"git -C $dir add a".exec[Exit]()
        sh"git -C $dir -c core.editor=true commit -q --no-edit".exec[Exit]()
        (gitOut(dir, "log", "-1", "--format=%P").cut(" ").size, gitOut(dir, "log", "-1", "--format=%s"))
      .assert(_ == ((2, "Merge branch 'feature'")))

      test(m"a merge stopped by git is continued natively"):
        val dir = gitRepo()
        diverged(dir, "base\n", "ours\n", "theirs\n")
        sh"git -C $dir merge feature".exec[Exit]()
        write(dir, "a", "resolved\n")
        val outcome = dir.open[Git.Worktree](Read & Write): worktree ?=>
          worktree.add(Operations.planePath(worktree, "a"))
          worktree.continue()

        ( outcome.isInstanceOf[Git.Sequence.Outcome.Completed], gitOut(dir, "log", "-1", "--format=%P").cut(" ").size,
          (dir / ".git" / "MERGE_HEAD").existent(), fsck(dir) )
      .assert(_ == ((true, 2, false, "")))

      test(m"abandoning a stopped merge restores the tree git sees as clean"):
        val dir = gitRepo()
        diverged(dir, "base\n", "ours\n", "theirs\n")
        val main = gitOut(dir, "rev-parse", "HEAD")
        dir.open[Git.Worktree](Read & Write): worktree ?=>
          worktree.merge(Git.Branch("feature"), worktree.head())
          worktree.abandon()
        (gitOut(dir, "status", "--porcelain"), gitOut(dir, "rev-parse", "HEAD") == main, read(dir, "a"))
      .assert(_ == (("", true, "ours\n")))

      test(m"cherryPick replays a commit keeping its author date"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "base")
        sh"git -C $dir switch -q -c feature".exec[Exit]()
        val feature = gitCommit(dir, "b", "b\n", "feature")
        sh"git -C $dir switch -q main".exec[Exit]()
        gitCommit(dir, "c", "c\n", "main work")
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.cherryPick(List(feature), worktree.head()) }

        ( gitOut(dir, "log", "--format=%s"), gitOut(dir, "log", "-1", "--format=%at") == gitOut(dir, "log", "-1", "--format=%at", feature.text),
          read(dir, "b"), fsck(dir) )
      .assert(_ == (("feature\nmain work\nbase", true, "b\n", "")))

      test(m"revert makes the inverse commit with git's message"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "base")
        val toRevert = gitCommit(dir, "b", "b\n", "add b")
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.revert(List(toRevert), worktree.head()) }
        (gitOut(dir, "log", "-1", "--format=%s"), (dir / "b").existent(), gitOut(dir, "status", "--porcelain"))
      .assert(_ == (("Revert \"add b\"", false, "")))

      test(m"rebase replays the branch onto main and reattaches HEAD"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "base")
        sh"git -C $dir switch -q -c feature".exec[Exit]()
        gitCommit(dir, "b", "b\n", "feature")
        sh"git -C $dir switch -q main".exec[Exit]()
        gitCommit(dir, "c", "c\n", "main work")
        sh"git -C $dir switch -q feature".exec[Exit]()
        val outcome = dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.rebase(Git.Branch("main"), worktree.head()) }

        ( outcome.isInstanceOf[Git.Sequence.Outcome.Completed], gitOut(dir, "log", "--format=%s"),
          gitOut(dir, "symbolic-ref", "HEAD"), (dir / ".git" / "rebase-merge").existent(), fsck(dir) )
      .assert(_ == ((true, "feature\nmain work\nbase", "refs/heads/feature", false, "")))

      test(m"git can continue a rebase the native backend stopped"):
        val dir = gitRepo()
        diverged(dir, "base\n", "ours\n", "theirs\n")
        sh"git -C $dir switch -q feature".exec[Exit]()
        val outcome = dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.rebase(Git.Branch("main"), worktree.head()) }
        write(dir, "a", "resolved\n")
        sh"git -C $dir add a".exec[Exit]()
        val exit = sh"git -C $dir -c core.editor=true rebase --continue".exec[Exit]()

        val result = ( outcome.isInstanceOf[Git.Sequence.Outcome.Stopped], exit == Exit.Ok, gitOut(dir, "log", "--format=%s"),
          gitOut(dir, "symbolic-ref", "HEAD") )
        result
      .assert(_ == ((true, true, "feature\nmain work\nbase", "refs/heads/feature")))

      test(m"a conflicting rebase is skipped natively"):
        val dir = gitRepo()
        diverged(dir, "base\n", "ours\n", "theirs\n")
        sh"git -C $dir switch -q feature".exec[Exit]()
        val outcome = dir.open[Git.Worktree](Read & Write): worktree ?=>
          worktree.rebase(Git.Branch("main"), worktree.head())
          worktree.skip()
        (outcome.isInstanceOf[Git.Sequence.Outcome.Completed], gitOut(dir, "log", "--format=%s"), gitOut(dir, "symbolic-ref", "HEAD"))
      .assert(_ == ((true, "main work\nbase", "refs/heads/feature")))

      test(m"a rebase git stopped is abandoned natively"):
        val dir = gitRepo()
        val feature = diverged(dir, "base\n", "ours\n", "theirs\n")
        sh"git -C $dir switch -q feature".exec[Exit]()
        sh"git -C $dir rebase main".exec[Exit]()
        dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.abandon() }
        (gitOut(dir, "rev-parse", "HEAD") == feature.text, gitOut(dir, "symbolic-ref", "HEAD"), gitOut(dir, "status", "--porcelain"))
      .assert(_ == ((true, "refs/heads/feature", "")))

    suite(m"Stash"):

      def write(dir: Path on Local, name: Text, content: Text): Unit =
        val file = dir / name
        if !file.existent() then file.create[File]()
        file.open[File](Write) { handle ?=> handle.write(Chain(content.in[Data])) }

      def read(dir: Path on Local, name: Text): Text = Command("cat", (dir / name).encode).exec[Text]()

      test(m"a native stash is one git lists and pops"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        write(dir, "a", "changed\n")
        val stashed = dir.open[Git.Worktree](Read & Write) { worktree ?=> worktree.stash() }
        val listed = gitOut(dir, "stash", "list")
        val clean = gitOut(dir, "status", "--porcelain")
        sh"git -C $dir stash pop -q".exec[Exit]()
        val result = (stashed.present, listed == t"stash@{0}: WIP on main: ${first.text.keep(7)} first", clean, read(dir, "a"))
        result
      .assert(_ == ((true, true, "", "changed\n")))

      test(m"a stash git made is popped natively"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        write(dir, "a", "changed\n")
        sh"git -C $dir stash -q".exec[Exit]()
        dir.open[Git.Worktree](Read & Write): worktree ?=>
          val entry = worktree.stashes().let(_.head.or(abort(Git.Error(Git.Error.Reason.NoSuchStash))))
          worktree.popStash(entry)
        (gitOut(dir, "status", "--porcelain"), gitOut(dir, "stash", "list"), read(dir, "a"))
      .assert(_ == ((" M a", "", "changed\n")))

      test(m"a stash with untracked files restores them on popping"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        write(dir, "d", "d\n")
        val gone = dir.open[Git.Worktree](Read & Write): worktree ?=>
          worktree.stash(includeUntracked = true)
          !(dir / "d").existent()
        val listed = gitOut(dir, "stash", "list")
        dir.open[Git.Worktree](Read & Write): worktree ?=>
          val entry = worktree.stashes().let(_.head.or(abort(Git.Error(Git.Error.Reason.NoSuchStash))))
          worktree.popStash(entry)
        (gone, listed.starts("stash@{0}: WIP on main"), gitOut(dir, "status", "--porcelain"))
      .assert(_ == ((true, true, "?? d")))

      test(m"dropping a stash natively leaves no stash ref for git"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        write(dir, "a", "changed\n")
        sh"git -C $dir stash -q".exec[Exit]()
        dir.open[Git.Worktree](Read & Write): worktree ?=>
          val entry = worktree.stashes().let(_.head.or(abort(Git.Error(Git.Error.Reason.NoSuchStash))))
          worktree.dropStash(entry)
        (gitOut(dir, "stash", "list"), sh"git -C $dir rev-parse -q --verify refs/stash".exec[Exit]() == Exit.Ok)
      .assert(_ == (("", false)))

      test(m"dropping the older of two stashes keeps the newer at the top"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        write(dir, "a", "one\n")
        sh"git -C $dir stash -q -m older".exec[Exit]()
        write(dir, "a", "two\n")
        sh"git -C $dir stash -q -m newer".exec[Exit]()
        dir.open[Git.Worktree](Read & Write): worktree ?=>
          val entry = worktree.stashes().let(_.reverse.head.or(abort(Git.Error(Git.Error.Reason.NoSuchStash))))
          worktree.dropStash(entry)
        gitOut(dir, "stash", "list")
      .assert(_ == "stash@{0}: On main: newer")

    suite(m"Local transport"):

      def write(dir: Path on Local, name: Text, content: Text): Unit =
        val file = dir / name
        if !file.existent() then file.create[File]()
        file.open[File](Write) { handle ?=> handle.write(Chain(content.in[Data])) }

      def bare(): Path on Local =
        val dir = freshDir()
        sh"git -C $dir init -q --bare -b main".exec[Exit]()
        dir

      def main: Git.Ref = Git.Refs.heads("main")

      test(m"a native push creates the branch in a bare repository git reads"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "b", "b\n", "second")
        val mirror = bare()
        val outcomes = dir.open[Git.Repo](Read & Write): repo ?=>
          repo.addRemote("mirror", mirror.encode)
          repo.push("mirror", List(Git.Refspec(main))).value.values.to[List]
        val created = outcomes.exists(_.isInstanceOf[Git.Push.Outcome.Created])
        (created, gitOut(mirror, "log", "--format=%s", "main"), gitOut(mirror, "fsck", "--strict"))
      .assert(_ == ((true, "second\nfirst", "")))

      test(m"a second push updates, and a rewritten history is rejected"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        val mirror = bare()
        dir.open[Git.Repo](Read & Write): repo ?=>
          repo.addRemote("mirror", mirror.encode)
          repo.push("mirror", List(Git.Refspec(main)))
        val second = gitCommit(dir, "b", "b\n", "second")
        val updated = dir.open[Git.Repo](Read & Write) { repo ?=> repo.push("mirror", List(Git.Refspec(main))).value.values.to[List] }
        sh"git -C $dir commit -q --amend -m rewritten".exec[Exit]()
        val rejected = dir.open[Git.Repo](Read & Write) { repo ?=> repo.push("mirror", List(Git.Refspec(main))).value.values.to[List] }
        val forced = dir.open[Git.Repo](Read & Write) { repo ?=> repo.push("mirror", List(Git.Refspec(main)), force = Git.Push.Force.Always).value.values.to[List] }

        ( updated.exists(_.isInstanceOf[Git.Push.Outcome.Updated]), rejected == List(Git.Push.Outcome.Rejected("non-fast-forward")),
          forced.exists(_.isInstanceOf[Git.Push.Outcome.Updated]), gitOut(mirror, "log", "-1", "--format=%s", "main") )
      .assert(_ == ((true, true, true, "rewritten")))

      test(m"pushing a deletion removes the remote branch"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        val mirror = bare()
        val outcomes = dir.open[Git.Repo](Read & Write): repo ?=>
          repo.addRemote("mirror", mirror.encode)
          repo.push("mirror", List(Git.Refspec(main), Git.Refspec(Git.Refs.heads("main"), Git.Refs.heads("other"))))
          repo.push("mirror", List(Git.Refspec(Unset, "refs/heads/other", false))).value.values.to[List]
        (outcomes.exists(_.isInstanceOf[Git.Push.Outcome.Deleted]), gitOut(mirror, "for-each-ref", "--format=%(refname)"))
      .assert(_ == ((true, "refs/heads/main")))

      test(m"remoteRefs lists the refs git ls-remote lists"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        sh"git -C $dir tag -a -m v1 v1".exec[Exit]()
        val other = gitRepo()
        val listed = other.open[Git.Repo](Read & Write): repo ?=>
          repo.addRemote("origin", dir.encode)
          repo.remoteRefs("origin").value.to[List].map { (ref, hash) => t"${hash.text}\t${ref.encode}" }.to[Set]
        // The handle maps refs by name, so `HEAD` and the peeled `^{}` entries have no place in it.
        listed == gitOut(dir, "ls-remote", "--refs", ".").cut("\n").to[Set]
      .assert(_ == true)

      test(m"a native fetch brings commits and tags git made, and sets FETCH_HEAD"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        val second = gitCommit(dir, "b", "b\n", "second")
        sh"git -C $dir tag -a -m v1 v1".exec[Exit]()
        val other = gitRepo()
        val fetched = other.open[Git.Repo](Read & Write): repo ?=>
          repo.addRemote("origin", dir.encode)
          repo.fetch("origin", tags = true).value.keys.to[List].map(_.encode).to[Set]

        ( fetched, gitOut(other, "rev-parse", "refs/remotes/origin/main") == second.text,
          gitOut(other, "rev-parse", "FETCH_HEAD") == second.text, gitOut(other, "fsck", "--strict", "--no-dangling"),
          gitOut(other, "cat-file", "-t", "v1") )
      .assert(_ == ((Set("refs/remotes/origin/main", "refs/tags/v1"), true, true, "", "tag")))

      test(m"a native clone is a repository git finds clean and complete"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "b", "b\n", "second")
        val target = freshDir()
        sh"rm -rf $target".exec[Exit]()
        Git.clone(dir, target)

        ( gitOut(target, "status", "--porcelain"), gitOut(target, "log", "--format=%s"), gitOut(target, "symbolic-ref", "HEAD"),
          gitOut(target, "config", "branch.main.remote"), gitOut(target, "config", "remote.origin.url") == dir.encode,
          gitOut(target, "rev-parse", "refs/remotes/origin/main") == gitOut(dir, "rev-parse", "main"), gitOut(target, "fsck", "--strict") )
      .assert(_ == (("", "second\nfirst", "refs/heads/main", "origin", true, true, "")))

      test(m"a shallow native clone is shallow to git"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "b", "b\n", "second")
        gitCommit(dir, "c", "c\n", "third")
        val target = freshDir()
        sh"rm -rf $target".exec[Exit]()
        Git.clone(dir, target, depth = 1)
        (gitOut(target, "rev-parse", "--is-shallow-repository"), gitOut(target, "log", "--format=%s"), gitOut(target, "fsck", "--strict"))
      .assert(_ == (("true", "third", "")))

      test(m"git fetches what a native push sent, and native fetches what git pushed"):
        val mirror = bare()
        val alpha = gitRepo()
        gitCommit(alpha, "a", "a\n", "first")
        alpha.open[Git.Repo](Read & Write): repo ?=>
          repo.addRemote("mirror", mirror.encode)
          repo.push("mirror", List(Git.Refspec(main)))
        val beta = freshDir()
        sh"rm -rf $beta".exec[Exit]()
        sh"git clone -q $mirror $beta".exec[Exit]()
        sh"git -C $beta config user.email octogenarian@test.local".exec[Exit]()
        sh"git -C $beta config user.name Octogenarian".exec[Exit]()
        sh"git -C $beta config commit.gpgsign false".exec[Exit]()
        gitCommit(beta, "b", "b\n", "second")
        sh"git -C $beta push -q origin main".exec[Exit]()
        val pulled = alpha.open[Git.Worktree](Read & Write): worktree ?=>
          worktree.pull("mirror", worktree.head(), branch = Git.Branch("main"), mode = Git.Pull.Mode.FastForwardOnly)
        (pulled.isInstanceOf[Git.Merge.Outcome.FastForwarded], gitOut(alpha, "log", "--format=%s"), gitOut(alpha, "status", "--porcelain"))
      .assert(_ == ((true, "second\nfirst", "")))

    suite(m"Remote transports"):

      def bare(): Path on Local =
        val dir = freshDir()
        sh"git -C $dir init -q --bare -b main".exec[Exit]()
        sh"git -C $dir config http.receivepack true".exec[Exit]()
        dir

      // A repository with two commits, pushed into a fresh bare repository, which is returned.
      def populated(): (Path on Local, Path on Local) =
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        gitCommit(dir, "b", "b\n", "second")
        val mirror = bare()
        sh"git -C $dir push -q $mirror main".exec[Exit]()
        (dir, mirror)

      // `git http-backend` as a CGI program behind the JDK's HTTP server, serving every repository
      // beneath `root`. (Python's CGI server would do, but it forwards only a fixed few request
      // headers, and `Git-Protocol`, which asks for protocol version 2, is not among them.)
      def withHttpServer[result](root: Path on Local)(block: Text => result): result =
        import com.sun.net.httpserver as cs

        val handler: cs.HttpHandler = exchange0 =>
          val exchange = exchange0.nn
          val uri = exchange.getRequestURI.nn
          val builder = ProcessBuilder("git", "http-backend").nn
          val env = builder.environment().nn
          env.put("GIT_PROJECT_ROOT", root.encode)
          env.put("GIT_HTTP_EXPORT_ALL", "1")
          env.put("REQUEST_METHOD", exchange.getRequestMethod.nn)
          env.put("PATH_INFO", uri.getPath.nn)
          env.put("QUERY_STRING", Option(uri.getQuery).getOrElse(""))
          env.put("REMOTE_ADDR", "127.0.0.1")
          val headers = exchange.getRequestHeaders.nn

          def forward(name: String, variable: String): Unit =
            val value = headers.getFirst(name)
            if value != null then env.put(variable, value)

          forward("Content-Type", "CONTENT_TYPE")
          forward("Content-Length", "CONTENT_LENGTH")
          forward("Git-Protocol", "HTTP_GIT_PROTOCOL")
          forward("Authorization", "HTTP_AUTHORIZATION")
          val process = builder.start().nn
          exchange.getRequestBody.nn.transferTo(process.getOutputStream.nn)
          process.getOutputStream.nn.close()
          val output = process.getInputStream.nn.readAllBytes().nn
          process.waitFor()

          // CGI output: header lines, a blank line, then the body.
          val separator = Primitive.indexOf(new String(output, "ISO-8859-1"), "\r\n\r\n")
          val headerText = new String(output, 0, separator, "ISO-8859-1")
          val bodyStart = separator + 4
          var status = 200

          Primitive.split(headerText, "\r\n").foreach: line =>
            val colon = Primitive.indexOf(line.nn, ':')
            if colon > 0 then
              val key = Primitive.trim(Primitive.substring(line.nn, 0, colon))
              val value = Primitive.trim(Primitive.substring(line.nn, colon + 1))

              if Primitive.equalsIgnoreCase(key, "Status")
              then status = Integer.parseInt(Primitive.split(value, " ").head.nn)
              else exchange.getResponseHeaders.nn.add(key, value)

          exchange.sendResponseHeaders(status, (output.length - bodyStart).toLong)
          exchange.getResponseBody.nn.write(output, bodyStart, output.length - bodyStart)
          exchange.close()

        val server = cs.HttpServer.create(java.net.InetSocketAddress("127.0.0.1", 0), 0).nn
        server.createContext("/", handler)
        server.start()
        val port = server.getAddress.nn.getPort

        try block(t"http://127.0.0.1:$port")
        finally server.stop(0)

      given TlsAcceptance = TlsAcceptance()
      import httpBackends.javaNetHttp

      test(m"a native clone over smart HTTP matches the repository git serves"):
        val (source, mirror) = populated()
        withHttpServer(mirror.parent.or(mirror)): base =>
          given Git.Backend = octogenarian.Native(List(SmartHttp()))
          val target = freshDir()
          sh"rm -rf $target".exec[Exit]()
          Git.clone(t"$base/${mirror.name}".as[HttpUrl], target)
          (gitOut(target, "log", "--format=%s"), gitOut(target, "status", "--porcelain"), gitOut(target, "fsck", "--strict"))
      .assert(_ == (("second\nfirst", "", "")))

      test(m"the native backend finds a transport imported from gitTransports"):
        val (source, mirror) = populated()
        withHttpServer(mirror.parent.or(mirror)): base =>
          import gitTransports.smartHttp
          val target = freshDir()
          sh"rm -rf $target".exec[Exit]()
          Git.clone(t"$base/${mirror.name}".as[HttpUrl], target)
          gitOut(target, "log", "--format=%s")
      .assert(_ == "second\nfirst")

      test(m"the native backend with no transport imported cannot reach a remote"):
        val (source, mirror) = populated()
        withHttpServer(mirror.parent.or(mirror)): base =>
          val target = freshDir()
          sh"rm -rf $target".exec[Exit]()
          capture[Git.Error](Git.clone(t"$base/${mirror.name}".as[HttpUrl], target)).reason
      .matches:
        case Git.Error.Reason.Unsupported(_) =>

      test(m"a second exclusive open of a repository is refused as busy"):
        val (source, mirror) = populated()
        source.open[Git.Repo](Exclusive & Write): first ?=>
          capture[Git.Error](source.open[Git.Repo](Exclusive & Write)(second ?=> ())).reason
      .matches:
        case Git.Error.Reason.Busy(_) =>

      test(m"a native push over smart HTTP is accepted by git's receive-pack"):
        val (source, mirror) = populated()
        gitCommit(source, "c", "c\n", "third")
        withHttpServer(mirror.parent.or(mirror)): base =>
          given Git.Backend = octogenarian.Native(List(SmartHttp()))
          val outcomes = source.open[Git.Repo](Read & Write): repo ?=>
            repo.addRemote("web", t"$base/${mirror.name}")
            repo.push("web", List(Git.Refspec(Git.Refs.heads("main")))).value.values.to[List]
          (outcomes.exists(_.isInstanceOf[Git.Push.Outcome.Updated]), gitOut(mirror, "log", "-1", "--format=%s", "main"), gitOut(mirror, "fsck", "--strict"))
      .assert(_ == ((true, "third", "")))

      test(m"a native fetch over smart HTTP brings what git pushed since"):
        val (source, mirror) = populated()
        val other = gitRepo()
        withHttpServer(mirror.parent.or(mirror)): base =>
          given Git.Backend = octogenarian.Native(List(SmartHttp()))
          other.open[Git.Repo](Read & Write): repo ?=>
            repo.addRemote("origin", t"$base/${mirror.name}")
            repo.fetch("origin")
          gitCommit(source, "c", "c\n", "third")
          sh"git -C $source push -q $mirror main".exec[Exit]()
          val fetched = other.open[Git.Repo](Read & Write) { repo ?=> repo.fetch("origin").value.keys.to[List].map(_.encode) }
          (fetched, gitOut(other, "log", "--format=%s", "refs/remotes/origin/main"), gitOut(other, "fsck", "--strict", "--no-dangling"))
      .assert(_ == ((List("refs/remotes/origin/main"), "third\nsecond\nfirst", "")))

      // An `ssh` which runs the remote command on this machine, so that the protocol is exercised
      // end to end against git's own `upload-pack` and `receive-pack`.
      def stubBin(): Path on Local =
        val bin = freshDir()
        val script = bin / "ssh"
        script.create[File]()
        script.open[File](Write): handle ?=>
          handle.write(Chain("#!/bin/sh\nfor last; do :; done\nexec sh -c \"$(printf '%s' \"$last\" | sed 's/^git-/git /')\"\n".in[Data]))
        sh"chmod +x $script".exec[Exit]()
        bin

      def withStubSsh[result](block: Environment ?=> result)(using base: Environment): result =
        val bin = stubBin()

        given stubbed: Environment = new Environment:
          def variable(name: Text): Optional[Text] =
            if name == "PATH" then t"${bin.encode}:${base.variable(name).or("/usr/bin:/bin")}" else base.variable(name)

          override def entries: Optional[Map[Text, Text]] =
            base.entries.let { entries => (entries.to[List].filter(_(0) != "PATH") + List(("PATH", variable("PATH").or("")))).to[Map] }

        block

      test(m"a native fetch over ssh matches the repository"):
        val (source, mirror) = populated()
        val other = gitRepo()
        withStubSsh:
          given Git.Backend = octogenarian.Native(List(SshCommand()))
          other.open[Git.Repo](Read & Write): repo ?=>
            repo.addRemote("origin", t"ssh://localhost${mirror.encode}")
            repo.fetch("origin", tags = true)
          (gitOut(other, "log", "--format=%s", "refs/remotes/origin/main"), gitOut(other, "fsck", "--strict", "--no-dangling"))
      .assert(_ == (("second\nfirst", "")))

      test(m"a native push over an scp-style ssh address is accepted by receive-pack"):
        val (source, mirror) = populated()
        gitCommit(source, "c", "c\n", "third")
        withStubSsh:
          given Git.Backend = octogenarian.Native(List(SshCommand()))
          val outcomes = source.open[Git.Repo](Read & Write): repo ?=>
            repo.addRemote("shell", t"localhost:${mirror.encode}")
            repo.push("shell", List(Git.Refspec(Git.Refs.heads("main")))).value.values.to[List]
          (outcomes.exists(_.isInstanceOf[Git.Push.Outcome.Updated]), gitOut(mirror, "log", "-1", "--format=%s", "main"))
      .assert(_ == ((true, "third")))

      // The native SSH client against the system's `sshd`, run unprivileged on a free port with
      // throwaway keys, as susurration's own tests run it; skipped where there is none. Each test
      // starts its own server: fume terminates a test's child processes when the test ends.
      if jnf.Files.isExecutable(jnf.Path.of("/usr/sbin/sshd").nn) then
        val sshDir = freshDir()
        def sshFile(name: Text): Text = (sshDir / name).encode
        def sshPath(name: Text): jnf.Path = jnf.Path.of(sshFile(name)).nn

        def keygen(kind: Text, name: Text): Unit =
          sh"ssh-keygen -q -t $kind -N ${""} -f ${sshFile(name)}".exec[Exit]()

        keygen("ed25519", "host")
        keygen("ed25519", "user")
        jnf.Files.copy(sshPath("user.pub"), sshPath("authorized_keys"))

        val sshdConfig = t"""ListenAddress 127.0.0.1
          |HostKey ${sshFile("host")}
          |PidFile none
          |AuthorizedKeysFile ${sshFile("authorized_keys")}
          |StrictModes no
          |PasswordAuthentication no
          |KbdInteractiveAuthentication no
          |AcceptEnv GIT_PROTOCOL
          |UsePAM no
          |""".stripMargin

        jnf.Files.writeString(sshPath("sshd_config"), sshdConfig)
        val sshUser: Text = java.lang.System.getProperty("user.name").nn

        def withSshd[result](block: Int => result): result =
          val port = summon[Tcp is Allocatable].unused()

          val process =
            ProcessBuilder
              ( "/usr/sbin/sshd", "-D", "-p", port.tt, "-f",
                sshFile("sshd_config") )
            . start().nn

          def ready(attempts: Int): Boolean =
            attempts > 0 && (
              safely { java.net.Socket("127.0.0.1", port).close(); true }.or(false) ||
              { Thread.sleep(50); ready(attempts - 1) } )

          try
            ready(100)
            block(port)
          finally process.destroy()

        given Ssh.HostKeys = Ssh.HostKeys.insecurelyAcceptAll

        given Ssh.Credentials =
          val keyText = jnf.Files.readString(sshPath("user")).nn
          Ssh.Credentials(Ssh.Signer(keyText.read[PrivateKey[Ed25519] in Pem]))

        test(m"a native fetch over the native SSH client matches the repository"):
          val (source, mirror) = populated()
          val other = gitRepo()
          withSshd: port =>
            given Git.Backend = octogenarian.Native(List(SshNative()))
            other.open[Git.Repo](Read & Write): repo ?=>
              repo.addRemote("origin", t"ssh://$sshUser@127.0.0.1:$port${mirror.encode}")
              repo.fetch("origin", tags = true)
            (gitOut(other, "log", "--format=%s", "refs/remotes/origin/main"), gitOut(other, "fsck", "--strict", "--no-dangling"))
        .assert(_ == (("second\nfirst", "")))

        test(m"a native push over the native SSH client is accepted by receive-pack"):
          val (source, mirror) = populated()
          gitCommit(source, "c", "c\n", "third")
          withSshd: port =>
            given Git.Backend = octogenarian.Native(List(SshNative()))
            val outcomes = source.open[Git.Repo](Read & Write): repo ?=>
              repo.addRemote("native", t"ssh://$sshUser@127.0.0.1:$port${mirror.encode}")
              repo.push("native", List(Git.Refspec(Git.Refs.heads("main")))).value.values.to[List]
            (outcomes.exists(_.isInstanceOf[Git.Push.Outcome.Updated]), gitOut(mirror, "log", "-1", "--format=%s", "main"))
        .assert(_ == ((true, "third")))

    suite(m"Signatures"):

      // An ed25519 key pair and an allowed-signers file naming the test identity as its principal.
      def keyPair(): (Path on Local, Path on Local) =
        val dir = freshDir()
        val key = dir / "key"
        sh"ssh-keygen -q -t ed25519 -N ${""} -f $key".exec[Exit]()
        val publicKey = Command("cat", t"${key.encode}.pub").exec[Text]().trim
        val allowed = dir / "allowed_signers"
        allowed.create[File]()
        allowed.open[File](Write) { handle ?=> handle.write(Chain(t"octogenarian@test.local $publicKey\n".in[Data])) }
        (key, allowed)

      test(m"a tag signed natively with ssh-keygen is one git verifies, and verifies natively"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        val (key, allowed) = keyPair()
        sh"git -C $dir config gpg.format ssh".exec[Exit]()
        sh"git -C $dir config gpg.ssh.allowedSignersFile $allowed".exec[Exit]()
        val signer = SshKeygen.Signer(key)
        given Git.Verifier = SshKeygen.Verifier(allowed)

        val verified = dir.open[Git.Repo](Read & Write): repo ?=>
          repo.annotatedTag(Git.Tag("v1"), first, "release", signer = signer)
          repo.verifyTag(Git.Tag("v1")).value

        (sh"git -C $dir tag -v v1".exec[Exit]() == Exit.Ok, verified)
      .assert(_ == ((true, Git.Verification.Good("octogenarian@test.local"))))

      test(m"a commit signed natively with ssh-keygen is one git verifies"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        val (key, allowed) = keyPair()
        sh"git -C $dir config gpg.format ssh".exec[Exit]()
        sh"git -C $dir config gpg.ssh.allowedSignersFile $allowed".exec[Exit]()
        (dir / "b").create[File]()
        (dir / "b").open[File](Write) { handle ?=> handle.write(Chain("b\n".in[Data])) }
        given Git.Verifier = SshKeygen.Verifier(allowed)

        val verified = dir.open[Git.Worktree](Read & Write): worktree ?=>
          worktree.add(Operations.planePath(worktree, "b"))
          val commit = worktree.commit("signed", worktree.head(), signer = SshKeygen.Signer(key))
          worktree.verifyCommit(commit)

        (sh"git -C $dir verify-commit HEAD".exec[Exit]() == Exit.Ok, verified)
      .assert(_ == ((true, Git.Verification.Good("octogenarian@test.local"))))

    suite(m"Linked worktrees"):

      test(m"git's linked worktrees are listed natively"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        val other = freshDir()
        sh"rm -rf $other".exec[Exit]()
        sh"git -C $dir worktree add -q --detach $other".exec[Exit]()
        dir.open[Git.Repo]() { repo ?=> repo.worktrees().value.map(_.path).to[Set] == Set(dir, other) }
      .assert(_ == true)

      test(m"a natively-added worktree is one git lists, with a clean checkout"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        val other = freshDir()
        sh"rm -rf $other".exec[Exit]()
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.addWorktree(other, first, detach = true) }
        val listed = gitOut(dir, "worktree", "list", "--porcelain").cut("\n").filter(_.starts("worktree "))
        ( listed == List(t"worktree ${dir.encode}", t"worktree ${other.encode}"), gitOut(other, "status", "--porcelain"),
          gitOut(other, "rev-parse", "HEAD") == first.text )
      .assert(_ == ((true, "", true)))

      test(m"a worktree added on a new branch has HEAD attached to it"):
        val dir = gitRepo()
        val first = gitCommit(dir, "a", "a\n", "first")
        val other = freshDir()
        sh"rm -rf $other".exec[Exit]()
        dir.open[Git.Repo](Read & Write) { repo ?=> repo.addWorktree(other, first, newBranch = Git.Branch("topic")) }
        (gitOut(other, "symbolic-ref", "HEAD"), gitOut(dir, "rev-parse", "topic") == first.text)
      .assert(_ == (("refs/heads/topic", true)))

      test(m"lock, unlock, move and remove agree with git's listing"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        val other = freshDir()
        sh"rm -rf $other".exec[Exit]()
        sh"git -C $dir worktree add -q --detach $other".exec[Exit]()
        val moved = freshDir()
        sh"rm -rf $moved".exec[Exit]()

        val (locked, afterMove) = dir.open[Git.Repo](Read & Write): repo ?=>
          def entry(path: Path on Local) = repo.worktrees().let(_.reap { case entry if entry.path == path => entry })
          entry(other).value.let { e => repo.lockWorktree(Stale(e), reason = "busy") }
          val locked = gitOut(dir, "worktree", "list", "--porcelain").contains("locked busy")
          entry(other).value.let { e => repo.unlockWorktree(Stale(e)) }
          entry(other).value.let { e => repo.moveWorktree(Stale(e), moved) }
          val afterMove = gitOut(moved, "rev-parse", "--show-toplevel") == moved.encode
          entry(moved).value.let { e => repo.removeWorktree(Stale(e)) }
          (locked, afterMove)

        val listed = gitOut(dir, "worktree", "list", "--porcelain").cut("\n").filter(_.starts("worktree "))
        (locked, afterMove, listed == List(t"worktree ${dir.encode}"))
      .assert(_ == ((true, true, true)))

      test(m"pruning removes the entry of a worktree whose directory has gone"):
        val dir = gitRepo()
        gitCommit(dir, "a", "a\n", "first")
        val other = freshDir()
        sh"rm -rf $other".exec[Exit]()
        sh"git -C $dir worktree add -q --detach $other".exec[Exit]()
        sh"rm -rf $other".exec[Exit]()
        val pruned = dir.open[Git.Repo](Read & Write) { repo ?=> repo.pruneWorktrees() }
        val listed = gitOut(dir, "worktree", "list", "--porcelain").cut("\n").filter(_.starts("worktree "))
        (pruned == List(other), listed == List(t"worktree ${dir.encode}"))
      .assert(_ == ((true, true)))
