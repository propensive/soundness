# Soundness's documentation

The documentation is kept in a [Jiku](https://github.com/propensive/jiku) store, in this
directory. The store holds every document in each language (`en`, and `fr` and the other
translations beneath it) at each release (0.76.0, 0.77.0 and so on, then `main` for what is not
yet released). It stores only the lines that differ from the point above.

The English at `main` is also in git as ordinary files, in `doc/` at the top of the repository.
That is the store's *live tree*: the documents are edited there, like any other file, and
`jiku tag` stores them in the store. Jiku never writes to `doc/`.

```
$EDITOR doc/standards/logging.md      # the English on main is edited where it is
jiku status                        # what is not yet stored, and what storing it leaves to do
jiku tag                           # store doc/ in the store, at en/main
```

Every other point — a translation, or the English of a release — is in the store alone. One
document is edited with `jiku edit`, and a whole point is checked out into the store's
working tree, `.jiku/work/tree/`, which git ignores:

```
jiku edit standards/logging.md fr  # the French of one document, in $EDITOR
jiku checkout fr main --indirect   # all the French, each line beside the English it translates
```

A value is given for each axis: without `main`, the release is the one last checked out, or the
oldest. This file is not in the store. It is an ordinary file in git, and no checkout touches
it.

## How an edit travels

A point is one value on each axis, such as `en` at `main` or `fr` at 0.76.0. Each point sits
below the point with the parent value on either axis: `main` below 0.77.0 below 0.76.0, and `fr`
below `en`. An edit checked in at a point is seen at every point below it which has not changed
the same lines. A correction to the English at 0.76.0 therefore appears in the English of every
later release, and marks its French translation as needing a look at each.

Every kind of change below comes down to two choices: the point at which the edit is stored,
and how far below that point it reaches.

| The change                                         | Where to make it                               |
|----------------------------------------------------|------------------------------------------------|
| New or changed text for the next release           | in `doc/`, then `jiku tag`                  |
| A correction to text that was already released     | `en` at that release, plain `checkin`          |
| A correction to one release, and no later one      | `en` at that release, `checkin --only release` |
| Translating, or revising a translation             | `jiku todo fr --checkout`, then `checkin`   |
| An English edit which leaves the translation right | `jiku tag`, then `jiku confirm` in `fr`  |
| A new language                                     | `jiku axis value language de en`            |
| A dialect                                          | `jiku axis value language en/GB en`         |

`jiku status` says what is not yet stored, in `doc/` and in the working tree, and `jiku
tag --dry-run` and `jiku checkin --dry-run` name the points an edit would change without
storing anything. Run the dry run first whenever the reach of an edit is in doubt.

## Changing what is not yet released

This is the usual case: a new tutorial section, an entry in the roadmap, a reworded
paragraph.

```
$EDITOR doc/standards/logging.md
jiku status                # the edits in doc/, and what they will leave to translate
jiku tag                   # store them at en/main, and so at fr/main
make docs                     # the English as the store now holds it, in out/doc
git add doc .jiku && git commit
```

`doc/` and `.jiku/` are committed together. `make docs`, which the checks run first, fails
while `doc/` has an edit which `jiku tag` has not stored. The tag reports the work it leaves
for translators:

```
  stored  modified  standards/logging.md
  leaves  language=fr release=main with 1 more line to translate
```

That work does not block the change. The French shows the English line until it is translated.

`jiku tag` here never takes a name. A release of Soundness is a git tag, and `jiku sync`
takes it up.

## Adding, removing and renaming documents

A new file in `doc/` is a new document at `main` and every point below it. `jiku tag`
stores it.

A deleted file is not removed by a plain `jiku tag`, which reports it as `missing` and skips
it. `jiku tag --remove` deletes it at `main` and below. The document stays in the releases
above: removed at `main`, it is still part of 0.77.0.

Documents are known by their paths, so a rename is a removal and an addition: store it with
`--remove`. The translation of the old document does not follow to the new one. Copy it across
in the translation's own checkout.

## Correcting what was already released

A released document is changed only to correct an error in it: a wrong signature, a broken
example, a misspelt name. The correction belongs at the release where the error first appeared,
so that every later release receives it.

Store whatever is unstored in `doc/` first (`jiku tag`), then check the release out, and
make the correction there:

```
jiku tag                                  # doc/ has nothing which is not in the store
jiku checkout en 0.76.0
$EDITOR .jiku/work/tree/soundness/modules/sockets.md
jiku checkin --dry-run                    # the points it would change
jiku checkin                              # 0.76.0, and every release after it
jiku export doc en main                   # bring doc/ up to the corrected English
```

`jiku edit soundness/modules/sockets.md en 0.76.0` does the first three of those for one
document, without a checkout.

The last step matters. The correction reaches `main` in the store, but `doc/` is never written
by Jiku, and still has the old lines: without the export, the next `jiku tag` would store
them again, and undo the correction at `main`. `git diff doc` then shows the correction as it
arrived.

Sometimes a correction is true of one release alone: a note about a defect which the next
release fixed, say. `--only release` keeps the edit to the release checked out, in every
language, and leaves later releases as they were:

```
jiku checkout en 0.76.0
$EDITOR .jiku/work/tree/soundness/modules/sockets.md
jiku checkin --only release               # en and fr at 0.76.0; not 0.77.0, not main
```

The French at that release goes stale where it translates the lines changed, as after any
English edit. The points of later releases are not touched.

## Translating

A translator need not know which release holds the work. `jiku todo` lists each piece at the
earliest point which has it, where doing it once does it for every later release:

```
jiku todo fr               # what is to be translated or checked, document by document
jiku todo fr --checkout    # check out the first of those points, ready to work on
jiku grid                  # every language at every release, at a glance
```

The checkout is an *indirect view*. Every line begins with a sigil and a space:

| Sigil | The line is                                                              |
|-------|--------------------------------------------------------------------------|
| (two spaces) | shared by the English and the translation, such as a line of code |
| `-`   | a line of the English                                                    |
| `+`   | the translation of the `-` lines above it                                |
| `?`   | a line of the English which has no translation yet                       |
| `!`   | the English which a translation was written against, before it changed   |

Translate a `?` line by adding `+` lines beneath it:

```
? # Soundness Module Layout Standards
+ # Disposition des modules
```

A `-` line with no `+` line beneath it is left out of the translation. A line which reads the
same in both languages, such as a line of TEL structure, still wants a `+` line, as a pair of
its own:

```
-   definition
+   definition
-       A small sample of a color.
+       Un petit échantillon d'une couleur.
```

Written as one run of `-` lines and one of `+` lines, the shared first line would be taken as
unchanged, and left as a line yet to be translated. Then check in, which says how much less
there is to do:

```
jiku checkin
  stored  modified  standards/module-layout.md
  leaves  language=fr release=0.76.0 with 1 fewer line to translate
```

`jiku checkout fr main --direct` shows the translation as plain documents, as a reader sees
it, with the English standing in wherever a line is not yet translated.

## Bringing a translation up to date

When the English beneath a translated passage changes, the translation is *stale*. It is still
shown to readers, and it is listed by `jiku todo` and `jiku status`. In the indirect view
the passage shows three things: the English it was written against (`!`), the English as it is
now (`-`), and the translation (`+`):

```
! A nameserver is an `Endpoint` of a UDP port. `query` sends a
- A nameserver is an `Endpoint` of a UDP port. `ask` sends a
+ Un serveur de noms est un `Endpoint` d'un port UDP. `query` envoie un
```

Correct the `+` lines, delete the `!` lines, and check in:

```
- A nameserver is an `Endpoint` of a UDP port. `ask` sends a
+ Un serveur de noms est un `Endpoint` d'un port UDP. `ask` envoie un
```

In a long document, most passages are not stale. A view against the change hides them, and
marks only what changed in the English since a release:

```
jiku ref 0.77.0            # what the English has changed since 0.77.0, and nothing else
jiku ref --parent          # back to the whole indirect view
jiku ref --none            # the plain translation
```

`jiku ref` changes the view and keeps the edits in the working tree.

## An English edit which leaves the translation right

A corrected typo or a re-wrapped paragraph changes English lines without changing what they
say. The translation is marked stale all the same, because Jiku cannot know. After storing
the English, confirm the translation as it stands:

```
$EDITOR doc/soundness/modules/audio.md
jiku tag                   # leaves fr/main with 1 more stale passage
jiku checkout fr main --indirect
jiku confirm soundness/modules/audio.md
```

`jiku confirm` clears every stale passage of the documents named, or of every document if
none is named. Read the passages first (`jiku status` lists them by line), and confirm by
path.

## Adding a language

A new language is a new value on the `language` axis, beneath the language it is translated
from:

```
jiku axis value language de en
jiku todo de --checkout    # de at 0.76.0, every line a `?`
```

Begin at the oldest release, as `todo` proposes. A translation made at 0.76.0 serves every later
release, and only the lines which later releases changed remain to translate there. A
translation begun at `main` leaves the released documents in English.

The new value is recorded in `.jiku/config.tel`. Commit that file with the first of the
translation. A translation may be checked in a document at a time, and published before it is
complete: untranslated lines read in the language above.

## Dialects and regional variants

A dialect is a value beneath its language whose name has the same language code. This store has
two: `en/GB` beneath `en`, which is American English, and `pt/PT` beneath `pt/BR`.

```
jiku axis value language en/GB en
jiku checkout en/GB 0.76.0 --direct
python3 etc/spelling.py --to-gb .jiku/work/tree   # "color" becomes "colour"
jiku checkin
```

Unlike a translation, a dialect starts complete. It has every line of its parent, nothing is
marked as untranslated, and `jiku todo en/GB` reports no work. Only the lines which the
dialect changes are stored, and every other line follows the parent: a later edit to the English
appears in `en/GB` without further work, unless it touches a line the dialect has changed, which
then becomes a stale passage to check. A *new* line arrives in the parent's form, and nothing
reports it: bring the dialect up to date with the translations, before a release.

`jiku checkout en/GB main --indirect` shows only the differences, as `-` and `+` pairs, and
is the quickest way to review them.

A dialect's edit obeys the same rules as any other. Checked in at `main`, it applies to `main`
alone. To give a spelling to every release, check the dialect out at the oldest release, or
check in with `--since 0.76.0`. Checked in from a direct view, an edit to a stale passage leaves
it marked stale: `jiku confirm` it afterwards.

- **`en/GB`** is the British spelling of the English and nothing more. `etc/spelling.py`, with
  its table of word pairs, produces it: run `--to-gb` over an `en/GB` checkout after the English
  changes, and check in. `etc/spelling.py --check`, which `make build` runs, keeps British
  spelling out of the English.
- **`pt/PT`** is European Portuguese, converted from the Brazilian line by line: vocabulary
  (`ficheiro`, `registo`, `utilizador`, `ecrã`, `pedido`, `âmbito`), the European spelling of
  the 1990 agreement (`facto`, `receção`, `anónimo`), and grammar (`está a ler`, enclisis). When
  a line of `pt/BR` is written or revised, write its European form too.

## Reading without checking out

```
jiku cat soundness/modules/sockets.md fr 0.76.0   # one document at a point
jiku export out/site fr 0.77.0                    # every document at a point, as plain files
jiku export out/site fr 0.77.0 --strict           # refuse while any translation work is left
```

The scripts in `etc/` which read the documents read such a copy, `out/doc`, made by `make docs`
(`jiku export out/doc en main`), and read neither `doc/` nor the working tree: `make docs`
refuses while `doc/` differs from the store.

## Keeping the store and the working tree in step

- **After a pull, a rebase or a branch switch** that changed `.jiku/`, run `jiku update`
  if a point is checked out. It brings the working tree up to the store as it now is, and
  carries the edits which are not checked in onto the new documents. `doc/` needs nothing: it
  and the store arrive together.
- **After a merge** in which two branches each stored `doc/`, the records at `main` may
  conflict as well as the documents. Resolve the documents in `doc/`, take either side's
  records, and run `jiku tag`, which makes the store agree with `doc/` as merged.
- **Before committing**, `jiku status --all` reports on every point, and `jiku check`
  verifies everything the store holds.
- **Commit** `doc/`, `.jiku/config.tel` and `.jiku/data/`, together. `.jiku/work/`,
  which holds the working tree and records what is checked out, is ignored by git. `doc/` and
  `.jiku/` are outside the CI input set, so a change to the documentation alone needs no new
  build to be attested.
- **To abandon edits** in `doc/`, restore the files with git; in the working tree, `jiku
  checkout <values> --force` discards whatever is not checked in.
- **After a release is tagged**, `jiku sync` takes the tag up as a value. Everything checked
  in at `main` becomes that release's, and `main` starts again beneath it. Commit the change to
  `.jiku/config.tel` and the records it moved in `.jiku/data/`. The next section says why
  this cannot wait.

`jiku <command> --help` describes each command.

## Keeping the store up to date

Two things go out of date if nobody looks: the releases, and the translations. Each has a check.

**The releases.** `jiku sync` makes a release of whatever is stored at `main` *when it is
run*, not of what was there when the tag was made. Run after other documentation has been
stored, it puts that later text into the release as well. So the sync is the first change after
a release: on a branch from the tagged commit, before any branch which changes `doc/` is merged.
`etc/check-doc-store.py`, which `make docs` runs (and so `make build` and `make attest`), fails
while a release tag which `HEAD` contains is not a value of the `release` axis.

**The translations.** `jiku tag` says what it leaves to translate, and nothing fails on it: the
English shows where a line has no translation. A change to `doc/` does not bring its
translations with it. They are made at a release: one pull request, the last before the tag,
brings every language and both dialects up to date, and `make translations` is its gate. A
contributor changes the English in `doc/` and nothing more; if they do not have Jiku, whoever
merges the change runs `jiku tag` for them.

```
jiku grid                  # every language at every release
make translations             # fails unless every cell of the grid is done
jiku todo fr --checkout    # the first point with work, in the view which shows it
```

In an indirect view, finish each run before checking in. A `?` line left directly above a `-`
and `+` pair is read with the pair, as one English run of two lines whose translation is the one
`+` line: the first line is then left out of the translation. A line which reads the same in
both languages is a pair of its own, as above.

## A release which was not synced

If a release was tagged and documentation was stored at `main` before `jiku sync` was run,
the sync can no longer be used: it would give the release everything stored since. (Nor can the
release's text be restored afterwards with `checkin --only release`, which leaves the
translations of every later line behind.) The release is added beneath `main` instead, empty,
and its text is stored into it. This is how 0.78.0 and 0.79.0 were made.

1. Add the value by hand to the `release` axis in `.jiku/config.tel`, between the last release
   and `main`, and make it `main`'s parent. Its name is the first twelve digits of the tag's
   commit:

   ```
   value
     name 167580e9fc1e
     parent 9f0bb13ad599
     label 0.78.0
     commit 167580e9fc1e51bc762eab19e53f912f2e4d01b7
   ```

   Nothing has changed yet: the release reads as the one above it, and `main` as before.
   `jiku sync` now reports nothing new.

2. Get the documentation as it was released, from the store of the tagged commit, in English and
   in each language:

   ```
   git worktree add /tmp/at-0.78.0 0.78.0
   (cd /tmp/at-0.78.0 && jiku export /tmp/0.78.0/en en main && jiku export /tmp/0.78.0/fr fr main)
   ```

3. Store the English at the release. The edit reaches `main` only where `main` has not changed
   the same lines, so store `doc/` again afterwards, and check both:

   ```
   jiku checkout en 0.78.0
   rsync -a --delete /tmp/0.78.0/en/ .jiku/work/tree/
   jiku checkin --remove
   jiku tag
   jiku export /tmp/check en 0.78.0 && diff -r /tmp/check /tmp/0.78.0/en
   ```

4. Store each translation at the release from its plain documents, in a direct view. Lines which
   are the same in both languages cannot be given a translation there, and are paired in the
   indirect view afterwards. The passages left marked stale are those whose English changed at
   this release: where the release's own translation was complete, they are right as stored, and
   are confirmed.

   ```
   jiku checkout fr 0.78.0 --direct
   rsync -a /tmp/0.78.0/fr/ .jiku/work/tree/
   jiku checkin
   jiku checkout fr 0.78.0 --indirect     # pair the `?` lines which are code, and check in
   jiku confirm <path>…
   ```

5. With several releases to add, add all the values first, then do steps 2 to 4 for each, the
   oldest first. Finish with `jiku grid`, `jiku check`, and an export of each language at
   `main` compared with one made before the work began.

The English at `main` is then marked stale wherever a release above it now differs. It is the
live tree's, which `jiku checkout` refuses, so `jiku confirm` cannot reach it: until
Jiku can, take the line `live doc` out of `.jiku/config.tel`, check out `en main`, confirm,
and put the line back.
