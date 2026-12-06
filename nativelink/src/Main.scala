// A native application exercising a representative slice of the Native-capable modules, so that
// `soundness.nativelink.binary` LINKS them through the Scala Native `tools` linker — turning any
// reachable reference to an unimplemented `java.*` API into a link-time error (the native
// counterpart of `jslink`). It also runs a real C foreign call lowered by xenophile's `NativeInvoke`.
package nativelink

import soundness.*
import prepositional.*

object Main:
  // The libc definitions, declared with the hellenism-free string-path `Interface` (hellenism's
  // `cp"…"` does not cross-compile to native). `getpid` is a nullary C function returning `int`.
  given libc: (Interface in Native at "/nativelink/libc.h") =
    Interface[Native]("/nativelink/libc.h")

  // A file held for changing in place: in a method of its own, since its `try` would otherwise
  // make every call in `main` one which may unwind, and Scala Native 0.5.12 miscompiles a
  // `Unit` call through a function pointer there.
  // What is stored, moved and written is read back through a second, read-only mapping once
  // the holding is closed; the file grows across pages; and a second holding is refused.
  private def held(fs: FilesystemBackend on Linux): Boolean =
    import codepages.utf8Codepage
    val ledger: Path on Linux = unsafely((% / "var" / "tmp" / "soundness-native-ledger").on[Linux])
    if fs.exists(ledger, false) then unsafely(fs.delete(ledger))
    val holding = unsafely(fs.holding(ledger, 16L, Unset))
    holding.set32(0L, 1599L)
    holding.set16(4L, 0x1616)
    holding.set8(6L, 0x23)
    holding.expand(24576L)
    holding.set64(16384L, 0x0102030405060708L)
    holding.write(20000L, t"Hamlet".in[Data])
    holding.move(0L, 8L, 8L)
    holding.zero(4L, 4L)
    val within = holding.u32(8L) == 1599L && holding.u64(16384L) == 0x0102030405060708L

    val refused =
      try
        unsafely(fs.holding(ledger, 0L, Unset)).close()
        false
      catch case _: Io.Error => true

    holding.close()
    val mapping = unsafely(fs.mapping(ledger))

    val kept =
      mapping.size == 24576L && mapping.u32(0L) == 1599L && mapping.u32(4L) == 0L
      && mapping.u32(8L) == 1599L && mapping.u16(12L) == 0x1616 && mapping.u8(14L) == 0x23
      && mapping.u64(16384L) == 0x0102030405060708L && mapping.same(20000L, t"Hamlet".in[Data])

    mapping.unmap()
    val again = unsafely(fs.holding(ledger, 0L, Unset))
    val reopened = again.size == 24576L && again.u32(8L) == 1599L
    again.close()
    unsafely(fs.delete(ledger))
    val out = java.lang.System.out.nn
    out.println("hold: stored and read back = "+(within && kept)+", second refused = "+refused)
    out.println("hold: reopened at its size = "+reopened)
    within && kept && refused && reopened

  def main(args: Array[String]): Unit =
    val out = java.lang.System.out.nn

    // vacuous
    val present: Optional[Int] = 34
    val absent: Optional[Int] = Unset
    out.println(scala.Universal.toString(present.or(0) + absent.or(8)))

    // gossamer
    out.println(t"hello, ${args.length} args".s)

    // hypotenuse
    val n: U64 = 42
    out.println(scala.Universal.toString(n))

    // spectacular
    out.println(43.show.s)

    // aviation
    out.println(scala.Universal.toString(calendars.gregorianCalendar.daysInYear(Year(2000))))

    // xenophile native C FFI: real libc calls lowered by `NativeInvoke` — a nullary call and
    // (v2) calls with primitive arguments.
    val pid: Int = Foreign["library", Native].getpid().call[Int]()
    out.println("pid via native FFI: "+pid)

    val absolute: Int = Foreign["library", Native].abs(-7).call[Int]()
    out.println("abs(-7) via native FFI: "+absolute)

    val power: Double = Foreign["library", Native].pow(2.0, 10.0).call[Double]()
    out.println("pow(2, 10) via native FFI: "+power)

    // (v3) a string argument marshalled to a `CString`, and a string result read back.
    val length: Long = Foreign["library", Native].strlen(t"hello, world").call[Long]()
    out.println("strlen(hello, world) via native FFI: "+length)

    val home: Text = Foreign["library", Native].getenv(t"HOME").call[Text]()
    out.println("getenv(HOME) via native FFI: "+home.s)

    // (v4) raw pointers: a pointer-returning call (`malloc`), an `Address` argument satisfying a
    // `void*` parameter (`memset`, whose pointer result is discarded into an `Address` too), and
    // `free` returning `void` — the round-trip proving `Address` flows in both directions.
    val block: Address = Foreign["library", Native].malloc(32L).call[Address]()
    out.println("malloc(32) via native FFI: isNull = "+block.isNull)
    val filled: Address = Foreign["library", Native].memset(block, 0, 32L).call[Address]()
    out.println("memset(block, 0, 32) via native FFI: same = "+(filled.address == block.address))
    Foreign["library", Native].free(block).call[Unit]()
    out.println("free(block) via native FFI: ok")

    // galilei: a real filesystem round-trip driven straight through the native `FilesystemBackend`
    // (Scala Native javalib) — create a directory, observe it, delete it, observe it gone.
    import galilei.filesystemBackends.scalaNativeFilesystem
    val fs = summon[FilesystemBackend on Linux]
    val dir: Path on Linux = unsafely((% / "var" / "tmp" / "soundness-native-fs").on[Linux])
    if fs.exists(dir, false) then unsafely(fs.delete(dir))
    out.println("fs: exists before mkdir = "+fs.exists(dir, false))
    unsafely(fs.createDirectory(dir, Unset))
    out.println("fs: exists after mkdir  = "+fs.exists(dir, false))
    unsafely(fs.delete(dir))
    out.println("fs: exists after delete = "+fs.exists(dir, false))

    // Write a file through the backend's `open`, then read it back — real file-content I/O.
    import codepages.utf8Codepage
    val file: Path on Linux = unsafely((% / "var" / "tmp" / "soundness-native-file").on[Linux])
    if fs.exists(file, false) then unsafely(fs.delete(file))
    unsafely:
      fs.open(file, List(OpenFlag.Write, OpenFlag.Create), Unset): handle =>
        handle.writer(Chain(t"hello native fs".in[Data]))
    out.println("fs: file size after write = "+unsafely(fs.stat(file, false)).size)
    val readBytes = unsafely(fs.open(file, List(OpenFlag.Read), Unset)(_.reader().stdlib.map(_.length).sum))
    out.println("fs: bytes read back       = "+readBytes)
    unsafely(fs.delete(file))

    if !held(fs) then java.lang.System.exit(1)

    // ambience: read an environment variable through the core `Environment` backend, which uses
    // `System.getenv` — SN-supported, so it works on native with no separate backend (the same is
    // true of turbulence's stdio and capricious's randomness: their core givens use SN-supported
    // `System.*`/`java.util.Random` APIs).
    import environments.javaBaseEnvironment
    out.println("ambience HOME = "+summon[Environment].variable(t"HOME").or(t"?").s)

    // coaxial: a UDP loopback round-trip straight through the native `Socket.Backend` — bind a
    // datagram socket, dispatch a payload to it, receive it back.
    import coaxial.socketBackends.scalaNativeSockets
    val sb = summon[Socket.Backend]
    val udpPort = Port.unsafe[Udp](55555)
    val server = sb.listenUdp(udpPort, Unset, Nil)
    val courier = sb.routeUdpPort(udpPort, Unset, Nil)
    val payload: Data = t"ping".in[Data]
    unsafely(sb.dispatch(courier, summon[Data is Streamable by Data over Credit].stream(payload)))
    val packet = unsafely(sb.receive(server))
    sb.unbind(server)
    out.println("udp: received "+packet.data.length+" bytes = "+packet.data.to[List].stdlib.map(_.toChar).mkString)

    // ...and a TCP loopback round-trip: listen, dial back into the listener, write the payload and
    // hang up (so the server-side read sees EOF), then accept and read it back through the duplex.
    // The kernel's listen backlog completes the handshake and buffers the payload, so the
    // single-threaded dial → write → accept → read sequence never blocks.
    val tcpPort = Port.unsafe[Tcp](55556)
    val tcpServer = unsafely(sb.listenTcp(tcpPort, Unset, Nil))
    val client = unsafely(sb.dialTcpPort(tcpPort, Unset, Nil))
    sb.request(client, summon[Data is Streamable by Data over Credit].stream(payload))
    sb.hangUp(client)
    val duplex = unsafely(sb.accept(tcpServer))
    val received = unsafely(duplex.source.memoize)
    duplex.close()
    sb.shutdown(tcpServer)
    out.println("tcp: received "+received.length+" bytes = "+received.to[List].stdlib.map(_.toChar).mkString)

    // parasite: real concurrency through the native supervisors — `virtualThreading` resolves to
    // the platform-thread twin (no Loom on native), and two workers running concurrently under
    // `supervise` prove forking, awaiting and cross-thread promise completion all work.
    locally:
      import parasite.*, threads.virtualThreads, probates.cancelProbate
      import contingency.strategies.throwUnsafely

      supervise:
        val first = async:
          Thread.sleep(10)
          21

        val second = async(21)
        out.println("parasite: async sum = "+(first.await() + second.await()))

    // guillotine: a command run on a pseudo-terminal through the posixlib `PtyProcess` — the child
    // must see a terminal on its standard streams, and the window size set on the master must be
    // what `stty` reports inside it.
    locally:
      import workingDirectories.javaBaseWorkingDirectory
      import environments.javaBaseEnvironment
      import contingency.strategies.throwUnsafely
      given (Exec.Event is Loggable) = Loggable.silent[Exec.Event]
      val terminal = sh"sh -c '[ -t 0 ] && [ -t 1 ] && [ -t 2 ] && echo terminal'".pty().exec[Text]()
      out.println("pty: child sees a terminal = "+(terminal.trim == t"terminal"))
      val size = sh"stty size".pty(100, 30).exec[Text]()
      out.println("pty: stty size = "+size.trim.s+" (expected 30 100)")

    // enigmatic: OpenSSL crypto through xenophile's cross-compiled C navigation — the same
    // `OpensslCrypto` source that runs on the JVM via Panama, here materialized as direct C
    // calls. The HMAC is checked against RFC 4231-style known output, and AES/CBC round-trips.
    val mac = enigmatic.OpensslCrypto.hmac(t"HmacSHA256").mac(t"key".in[Data], t"message".in[Data])
    val hex = mac.to[List].stdlib.map(b => String.format("%02x", Int.box(b & 255))).mkString
    out.println("hmac-sha256(key, message) = "+hex)
    out.println("hmac verified = "+(hex == "6e9ef29b75fffc5b7abae527d58fdadb2fe42e7219011976917343065f58ed4a"))

    val aes = enigmatic.OpensslCrypto.aes
    val aesKey = aes.generateKey(256)
    val aesIv = enigmatic.OpensslCrypto.random.bytes(16)
    val secret = t"attack at dawn!!".in[Data]
    val sealed0 = aes.encrypt(t"AES/CBC/PKCS7", aesKey, aesIv, secret)
    val opened = aes.decrypt(t"AES/CBC/PKCS7", aesKey, 16, sealed0)
    out.println("aes-256-cbc round-trip = "+(opened.to[List] == secret.to[List]))

    // coaxial TLS: a real HTTPS exchange through the OpenSSL-backed `SecureEndpoint` — the one
    // networked scenario, so gated on `SOUNDNESS_CI_ONLINE` like wasm-e2e's outgoing-HTTP check.
    if java.lang.System.getenv("SOUNDNESS_CI_ONLINE") == "1" then
      import internetAccess.online
      val secure = coaxial.SecureEndpoint(t"example.com", 443)
      val tlsDuplex = unsafely(summon[coaxial.SecureEndpoint is Connectable].connect(secure, Unset))
      val request = t"HEAD / HTTP/1.0\r\nHost: example.com\r\nConnection: close\r\n\r\n".in[Data]
      tlsDuplex.send(summon[Data is Streamable by Data over Credit].stream(request))
      val response = unsafely(tlsDuplex.source.memoize)
      tlsDuplex.close()
      val status = response.to[List].stdlib.takeWhile(_ != 13).map(_.toChar).mkString
      out.println("tls: "+status+" ("+response.length+" bytes)")
