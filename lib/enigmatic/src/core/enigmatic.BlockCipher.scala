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
package enigmatic

import scala.caps

import anticipation.*
import beneficence.*
import contingency.*
import denominative.*
import gastronomy.{Concession, Permit}
import gossamer.*
import prepositional.*
import vacuous.*
import zephyrine.*

// The vocabulary a block cipher is parameterized by: its `Mode` of operation (`Cbc`, `Ecb`, `Ctr`,
// `Cfb`, `Ofb`) and its `Padding` (`Pkcs7`, `Iso10126`, `NoPadding`), as in
// `Aes[256] over BlockCipher.Cbc against BlockCipher.Pkcs7`.
object BlockCipher:
  object Mode:
    def apply[mode](name0: Text, usesIv0: Boolean, blockAligned0: Boolean)
    :   mode is Mode =

      new Mode:
        type Self = mode
        val name: Text = name0
        val usesIv: Boolean = usesIv0
        val blockAligned: Boolean = blockAligned0

  // `blockAligned` is true for block-structured modes (ECB, CBC) which, with
  // `NoPadding`, require the input length to be a multiple of the block size; it is
  // false for stream-style modes (CTR, CFB, OFB) which accept any length.

  trait Mode extends Typeclass:
    def name: Text
    def usesIv: Boolean
    def blockAligned: Boolean

  object Cbc:
    given mode: Cbc is Mode = Mode(t"CBC", true, true)

  sealed trait Cbc

  object Ecb:
    // ECB reveals plaintext structure and is gated as a "disallowed" mode: summoning
    // its mode evidence (for either direction, or even key generation) needs a permit.
    given mode: (erased permit: Permit[Concession.Ecb]) => (Ecb is Mode) =
      Mode(t"ECB", false, true)

  sealed trait Ecb

  object Ctr:
    given mode: Ctr is Mode = Mode(t"CTR", true, false)

  sealed trait Ctr

  object Cfb:
    given mode: Cfb is Mode = Mode(t"CFB", true, false)

  sealed trait Cfb

  object Ofb:
    given mode: Ofb is Mode = Mode(t"OFB", true, false)

  sealed trait Ofb

  object Padding:
    def apply[padding](name0: Text): padding is Padding = new Padding:
      type Self = padding
      val name: Text = name0

  // `verify` is a no-op for paddings that accept any input length. `NoPadding`
  // overrides it to reject misaligned input (for block-structured modes), raising a
  // `Crypto.Error` through the `Tactic` its `given` captures — which is why
  // constructing a `NoPadding` cipher, and hence encrypting with one, demands a
  // `Tactic[Crypto.Error]` in scope while all other paddings remain total.

  trait Padding extends Findable:
    type Self
    def name: Text
    def verify(length: Int, blockSize: Int, blockAligned: Boolean): Unit = ()

  object Pkcs7:
    // The JDK calls PKCS#7 padding "PKCS5Padding" for historical reasons.
    given padding: Pkcs7 is Padding = Padding(t"PKCS5Padding")

  sealed trait Pkcs7

  object Iso10126:
    given padding: Iso10126 is Padding = Padding(t"ISO10126Padding")

  sealed trait Iso10126

  object NoPadding:
    given padding: (tactic: Tactic[Crypto.Error]) => ((NoPadding is Padding)^{tactic}) =
      new Padding:
        type Self = NoPadding
        val name: Text = t"NoPadding"

        override def verify(length: Int, blockSize: Int, blockAligned: Boolean): Unit =
          if blockAligned && length%blockSize != 0
          then abort(Crypto.Error(Crypto.Error.Reason.IllegalBlockSize))

  sealed trait NoPadding

// A block cipher's type-level *policy* (which mode and padding apply, whether an
// IV is needed and how input length is checked) lives here; the byte-level
// *mechanics* are delegated to the in-scope `Crypto` provider's
// `Crypto.SymmetricCipher`, captured at construction by the algorithm's given.
abstract class BlockCipher
  ( val algorithm: Text,
    mode:          BlockCipher.Mode,
    padding:       BlockCipher.Padding,
    cipher:        Crypto.SymmetricCipher )
extends Cipher, Encryption, Symmetric:
  type Transport
  type Contrast

  private def transformation: Text = t"$algorithm/${mode.name}/${padding.name}"

  // The initialization vector is supplied explicitly by the caller; modes that
  // don't use one (ECB) ignore it.
  def encrypt(bytes: Data, key: Data, vector: InitializationVector): Data =
    val blockSize = cipher.blockSize(transformation)
    padding.verify(bytes.length, blockSize, mode.blockAligned)
    val iv: Optional[Data] = if mode.usesIv then vector(blockSize) else Unset
    cipher.encrypt(transformation, key, iv, bytes)

  // Streaming encryption feeds each chunk through the provider's `Cipher.Session`,
  // mirroring `turbulence.Compression`. The IV (if any) is emitted as the first
  // chunk; the `NoPadding` alignment check happens at end-of-stream, where the
  // total length is finally known.
  def encryptStream(stream: Chain[Data], key: Data, vector: InitializationVector)
  :   Chain[Data] =

    val blockSize = cipher.blockSize(transformation)
    val iv: Optional[Data] = if mode.usesIv then vector(blockSize) else Unset
    val session = cipher.stream(transformation, key, iv)
    val prefix: Chain[Data] = iv.lay(Chain())(Chain(_))

    def recur(stream: Chain[Data], total: Int): Chain[Data] = stream match
      case head #:: tail =>
        val updated = session.update(head)
        val rest = recur(tail, total + head.length)
        // `Chain.cons` (asInstanceOf-based) rather than `#::` here: the extension cons
        // trips separation checking on the captured `rest`.
        if updated.length > 0 then Chain.cons(updated, rest) else rest

      case _ =>
        padding.verify(total, blockSize, mode.blockAligned)
        val last = session.finish()
        if last.length > 0 then Chain(last) else Chain()

    prefix #::: recur(stream, 0)

  // Kernel-native streaming encryption: the same session-driven
  // transformation as `encryptStream`, as a pipeline stage. The IV (if any)
  // is the stage's first output, and the `NoPadding` alignment check runs at
  // end-of-stream, exactly as in the whole-value and `Chain` forms.
  def encrypt
    ( consume stream: (Stream[Data] over Credit)^, key: Data, vector: InitializationVector )
    ( using Buffering )
  :   (Stream[Data] over Credit)^ =

    val blockSize = cipher.blockSize(transformation)
    val iv: Optional[Data] = if mode.usesIv then vector(blockSize) else Unset
    val session = cipher.stream(transformation, key, iv)
    val finalise: Int => Unit = total => padding.verify(total, blockSize, mode.blockAligned)

    Universal.cast[(Stream[Data] over Credit)^](stream.viaDuct(CipherDuct(session, iv, finalise)))

  // Kernel-native streaming decryption. The leading IV block (for modes that
  // use one) is consumed off the stream before the session begins. NOTE: an
  // AEAD mode (GCM) releases no plaintext until its tag verifies at
  // end-of-stream — the provider buffers the whole message internally — so
  // streaming decryption of AEAD input bounds no memory; it is offered for
  // API uniformity only.
  def decrypt(consume stream: (Stream[Data] over Credit)^, key: Data)
    ( using buffering: Buffering, tactic: Tactic[Crypto.Error] )
  :   (Stream[Data] over Credit)^ =

    val ivSize = if mode.usesIv then cipher.blockSize(transformation) else 0

    // Locals rather than field accesses inside the lambda: a `start` that captured `this`
    // would poison the consumed `DecipherDuct` argument below.
    val cipher0 = cipher
    val transformation0 = transformation
    val usesIv = mode.usesIv

    val start: Data => Cipher.Session = iv =>
      cipher0.decryptStream(transformation0, key, if usesIv then iv else Unset)

    // The duct retains the ambient tactic, which the `consume` formal cannot see is not an
    // aliased writer.
    // [by-name-receiver] duct argument shares ambient tactic with consumed stream
    scala.caps.unsafe.unsafeAssumeSeparate:
      Universal.cast[(Stream[Data] over Credit)^]
        ( stream.viaDuct(DecipherDuct(start, ivSize, tactic)) )

  def decrypt(bytes: Data, key: Data): Data =
    val ivSize: Optional[Int] = if mode.usesIv then cipher.blockSize(transformation) else Unset
    cipher.decrypt(transformation, key, ivSize, bytes)

  def genKey(): Data = cipher.generateKey(keySize)

  def privateToPublic(key: Data): Data = key

// The session-driven cipher transformation as a `Duct`: input windows feed
// `Cipher.Session.update`, whose output (of arbitrary size — a block cipher
// may buffer or release several blocks) stages in `pending` and delivers as
// the target window allows. `prefix` (the IV) delivers before any ciphertext;
// `finalise` sees the total input length at end-of-stream, before the final
// block is flushed.
private[enigmatic] final class CipherDuct
  ( session: Cipher.Session, prefix: Optional[Data], finalise: Int => Unit )
extends Duct[Data, Data]:
  type Transport = Credit
  type Upstream = Credit

  private var pending: Data = prefix.or(Data())
  private var offset: Int = 0
  private var total: Int = 0
  private var finished: Boolean = false

  def regulation: Credit is Regulation = summon[Credit is Regulation]
  def translate(demand: Credit): Credit = demand

  private update def deliver(target: scala.Array[Byte], targetOffset: Int, targetSpace: Int): Int =
    val count = targetSpace.min(pending.length - offset)

    if count > 0 then
      System.arraycopy(Array.unsafeJvm(pending), offset, target, targetOffset, count)
      offset += count

    count

  update def step(source: Region[Data])(range: Interval in source.type)
    (target: Slate[Data])(space: Interval in target.type)
  :   Duct.Progress =

    val sourceLength = (range: Interval).size
    val targetInterval: Interval = space
    val targetOffset = targetInterval.start.n0
    val targetSpace = targetInterval.size

    if offset < pending.length then Duct.Progress(0, target.borrow(space)(deliver(_, _, _)))
    else
      val chunk = source.materialize(range)
      total += sourceLength
      pending = session.update(chunk)
      offset = 0
      Duct.Progress(sourceLength, target.borrow(space)(deliver(_, _, _)))

  override update def flush(target: Slate[Data])(space: Interval in target.type): Int =
    val targetInterval: Interval = space
    val targetOffset = targetInterval.start.n0
    val targetSpace = targetInterval.size

    if offset < pending.length then target.borrow(space)(deliver(_, _, _))
    else if !finished then
      finished = true
      finalise(total)
      pending = session.finish()
      offset = 0
      target.borrow(space)(deliver(_, _, _))
    else
      0

// Streaming decryption's IV-prefix state machine (the `Inflation` header
// precedent): the leading `ivSize` bytes accumulate before the session can
// exist; thereafter this delegates to a `CipherDuct` around the started
// session. A stream that ends before a whole IV arrives starts the session
// with the truncated prefix, and the provider raises its own (accurate)
// invalid-parameter error.
private[enigmatic] final class DecipherDuct
  ( start: Data => Cipher.Session, ivSize: Int, tactic: Tactic[Crypto.Error] )
extends Duct[Data, Data]:
  type Transport = Credit
  type Upstream = Credit

  // Turn the provider's end-of-stream verification failure (an AEAD tag
  // mismatch, or corrupt padding on a block mode) into a typed `Crypto.Error`
  // as the final window is pulled, rather than leaking the JCE exception.
  private def detail(error: Throwable): Optional[Text] = error.getMessage match
    case null         => Unset
    case text: String => text.tt

  private val header: scala.Array[Byte] = new scala.Array[Byte](ivSize)
  private var headerFilled: Int = 0

  // Untracked, cast-erased: the inner duct is reached only through this
  // stage's own exclusive methods.
  // [registry-lifetime] cast-erased inner duct handle field
  @caps.unsafe.untrackedCaptures
  private var inner: CipherDuct | Null = null

  private update def begin(): CipherDuct =
    CipherDuct(start(Array.unsafeFrozen(header.take(headerFilled))), Unset, _ => ())

  def regulation: Credit is Regulation = summon[Credit is Regulation]
  def translate(demand: Credit): Credit = demand

  update def step(source: Region[Data])(range: Interval in source.type)
    (target: Slate[Data])(space: Interval in target.type)
  :   Duct.Progress =

    inner match
      case duct0: CipherDuct =>
        // Re-asserts the exclusivity the untracked field forgot, as at every cast rim.
        val duct = Universal.cast[CipherDuct^](duct0)
        duct.step(source)(range)(target)(space)

      case null =>
        val sourceInterval: Interval = range
        val take = sourceInterval.size.min(ivSize - headerFilled)

        source.borrow(range): (bytes, offset, _) =>
          System.arraycopy(bytes, offset, header, headerFilled, take)

        headerFilled += take
        if headerFilled == ivSize then inner = Universal.cast[CipherDuct](begin())
        Duct.Progress(take, 0)

  override update def flush(target: Slate[Data])(space: Interval in target.type): Int =
    inner match
      case duct0: CipherDuct =>
        val duct = Universal.cast[CipherDuct^](duct0)

        try duct.flush(target)(space)
        catch case error: Exception =>
          // Matched by class name (see `securityException`): `javax.crypto` types cannot be
          // referenced from this platform-neutral file. (`canThrowAny` only relicenses the
          // rethrow of the exceptions this handler does not match.)
          import unsafeExceptions.canThrowAny
          // The aborts are assumed separate: the error message closes over this duct only to
          // render the detail text; there is no aliased writer.
          failureReason(error).lay(throw error): reason =>
            // [by-name-receiver] abort message closes over duct holding the tactic
            scala.caps.unsafe.unsafeAssumeSeparate:
              tactic.abort(Crypto.Error(reason, detail(error)))

      case null =>
        inner = Universal.cast[CipherDuct](begin())
        flush(target)(space)
