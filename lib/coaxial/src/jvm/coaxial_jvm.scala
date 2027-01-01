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
package coaxial

import java.io as ji
import java.net as jn
import java.nio.ByteBuffer
import java.nio.channels as jnc
import java.nio.file as jnf
import java.util as ju

import scala.caps

import anticipation.*
import contingency.*
import denominative.*
import distillate.*
import hypotenuse.*
import murmuration.filter
import prepositional.*
import rudiments.*
import turbulence.*
import urticose.*
import vacuous.*
import zephyrine.*

// The `java.net`/`java.nio.channels` implementation of `Socket.Backend`, split out of
// `coaxial.core` so the platform-neutral socket API can cross-compile; other platforms (e.g. WASI)
// supply their own backend. Each handle type is a small ADT that preserves the exact Java
// representation each role needs — a TCP server binds a stream `ServerSocket` (which honours
// `setSoTimeout`), a Unix-domain server a `ServerSocketChannel`; a request/response exchange is a
// blocking `Socket` for TCP but a non-blocking `SocketChannel` for Unix-domain — so no per-role
// behaviour is lost.

// A bound, listening stream socket.
private enum ServerBinding:
  case Tcp(socket: jn.ServerSocket)
  case Domain(channel: jnc.ServerSocketChannel)

// A request/response client connection.
private enum ClientExchange:
  case Tcp(socket: jn.Socket)
  case Domain(channel: jnc.SocketChannel)

// A fire-and-forget datagram destination.
private case class UdpCourier(address: jn.InetAddress, port: Int, socket: jn.DatagramSocket)

// A bound datagram socket with the size of the buffer each datagram is received into.
private case class UdpBinding(socket: jn.DatagramSocket, datagramSize: Int)

// A channel joined to a multicast group on each of `interfaces`. Sends to the group select the
// outgoing interface on the channel, so they are serialised through the binding's mutex.
private case class MulticastBinding
  ( channel:      jnc.DatagramChannel,
    group:        jn.InetAddress,
    port:         Int,
    interfaces:   List[jn.NetworkInterface],
    datagramSize: Int ):

  val mutex: Mutex = Mutex()

// The local interfaces behind urticose's descriptions, by index; one no longer present is
// skipped.
private def interfacesOf(interfaces: List[NetworkInterface]): List[jn.NetworkInterface] =
  interfaces match
    case Nil => Nil

    case head :: tail =>
      Optional(jn.NetworkInterface.getByIndex(head.index)) match
        case nic: jn.NetworkInterface => nic :: interfacesOf(tail)
        case _                        => interfacesOf(tail)

// The JDK address from an IP: `getByAddress` copies the bytes it is handed, so one readable
// view serves every call.
private def inetAddress(ip: Ipv4 | Ipv6): jn.InetAddress =
  jn.InetAddress.getByAddress(Array.unsafeJvm(ip.bytes)).nn

// A datagram carrying `data` to `address`: the packet reads the array but never writes it.
private def datagram(data: Data, address: jn.InetAddress, port: Int): jn.DatagramPacket =
  jn.DatagramPacket(Array.unsafeJvm(data), data.length, address, port)

// The address of a received datagram's sender; every `InetAddress` is four or sixteen bytes, so
// one decoder accepts it.
private def senderOf(address: jn.InetSocketAddress): Ipv4 | Ipv6 =
  val bytes = Array.unsafeFrozen(address.getAddress.nn.getAddress.nn)
  safely(bytes.as[Ipv4]).or(safely(bytes.as[Ipv6])).or(Ipv4.Localhost)

// The `DatagramSize` option, consumed by the backend rather than set on the socket.
private def datagramSize(options: List[Socket.Option]): Int = options match
  case Nil                                      => 1472
  case Socket.Option.DatagramSize(bytes) :: _   => bytes
  case _ :: tail                                => datagramSize(tail)

package socketBackends:
  given javaBaseSockets: Socket.Backend = new Socket.Backend:
    type ServerSocket = ServerBinding
    type DatagramSocket = UdpBinding
    type MulticastSocket = MulticastBinding
    type Exchange = ClientExchange
    type Courier = UdpCourier

    // A pull endpoint over a readable channel: refill reads directly into the endpoint's buffer,
    // blocking until data arrives; EOF (`-1`) runs `onEnd` and terminates; an I/O failure aborts
    // with the bytes read so far.
    private def channelSource(channel: jnc.ReadableByteChannel)(onEnd: () -> Unit)
      ( using buffering: Buffering, tactic: Tactic[Truncation.Error] )
    :   (Stream[Data] over Credit)^{tactic, caps.any} =

      new Stream[Data]:
        type Transport = Credit

        private val capacity: Int = buffering.capacity(Substrate.Bytes)
        private val storage: scala.Array[Byte] = new scala.Array[Byte](capacity)
        private val wrapped: ByteBuffer = ByteBuffer.wrap(storage).nn
        private var start0: Int = 0
        private var limit0: Int = 0
        private var total: Long = 0
        private var ended: Boolean = false

        protected def storage0: AnyRef = Universal.cast[AnyRef](storage)
        def start: Int = start0
        def limit: Int = limit0
        update def skip(count: Int): Unit = start0 += count

        update def refill(demand: Credit): Optional[Int] =
          if limit0 > start0 then limit0 - start0
          else if ended then Unset
          else
            val granted = summon[Credit is Regulation].grant(demand)

            if granted == 0 then 0 else
              start0 = 0
              limit0 = 0
              wrapped.clear()
              wrapped.limit(capacity.min(granted))

              try channel.read(wrapped) match
                case -1 =>
                  ended = true
                  onEnd()
                  Unset

                case 0 =>
                  refill(demand)

                case count =>
                  total += count
                  limit0 = count
                  count

              catch case error: ji.IOException =>
                ended = true
                // Pre-read into a local: `abort`'s capture-polymorphic argument may
                // not hide this instance's state.
                val sent: Long = total
                abort(Truncation.Error(sent.b))

    //── Stream server (`Bindable` over TCP / Unix-domain) ──────────────────────────────────────
    def listenTcp(port: Tcp.Port, interface: Optional[MacAddress], options: List[Socket.Option])
    :   ServerBinding raises Bind.Error =

      val address: Optional[jn.InetAddress] = interface.let(interfaceFor(_)).let(bindAddress(_))

      val socket =
        try address.let(jn.ServerSocket(port.number, 50, _)).or(jn.ServerSocket(port.number))
        catch case error: ji.IOException => abort(Bind.Error(bindReason(error)))

      configure(socket, options)
      ServerBinding.Tcp(socket)

    def listenDomain(address: Uds, options: List[Socket.Option])
    :   ServerBinding raises Bind.Error =

      val socketAddress = jn.UnixDomainSocketAddress.of(address.address)

      val channel = jnc.ServerSocketChannel.open(jn.StandardProtocolFamily.UNIX).nn
      channel.configureBlocking(true)
      configure(channel, options)

      try channel.bind(socketAddress)
      catch case error: ji.IOException => abort(Bind.Error(bindReason(error)))

      ServerBinding.Domain(channel)

    def accept(socket: ServerBinding): Duplex raises Socket.Error = socket match
      case ServerBinding.Tcp(server) =>
        try
          val client = server.accept().nn

          streamsDuplex(client.getInputStream.nn, client.getOutputStream.nn): () =>
            client.close()

        catch case _: ji.IOException => abort(Socket.Error(Socket.Error.Reason.Accept))

      case ServerBinding.Domain(channel) =>
        try channelDuplex(channel.accept().nn)
        catch case _: ji.IOException => abort(Socket.Error(Socket.Error.Reason.Accept))

    def shutdown(socket: ServerBinding): Unit = socket match
      case ServerBinding.Tcp(server)     => server.close()
      case ServerBinding.Domain(channel) => channel.close()

    //── Datagram server (`Bindable` over UDP) ──────────────────────────────────────────────────
    def listenUdp(port: Udp.Port, interface: Optional[MacAddress], options: List[Socket.Option])
    :   UdpBinding =

      // Unbound at first, so that `ReuseAddress`/`ReusePort` take effect before the bind.
      val socket = jn.DatagramSocket(null: jn.SocketAddress | Null)
      configure(socket, options)

      interface.let(interfaceFor(_)).let: nic =>
        socket.setOption(jn.StandardSocketOptions.IP_MULTICAST_IF, nic)

      socket.bind(jn.InetSocketAddress(port.number))
      UdpBinding(socket, datagramSize(options))

    def receive(binding: UdpBinding): Packet raises Socket.Error =
      receiveFrom(binding.socket, binding.datagramSize)

    // Block for one datagram of up to `size` bytes; a timeout set on the socket is reported
    // apart from the other failures, as the one a caller may expect.
    private def receiveFrom(socket: jn.DatagramSocket, size: Int): Packet raises Socket.Error =
      val array = new scala.Array[Byte](size)
      val packet = jn.DatagramPacket(array, size)

      try socket.receive(packet)
      catch
        case _: jn.SocketTimeoutException => abort(Socket.Error(Socket.Error.Reason.Timeout))
        case _: ji.IOException            => abort(Socket.Error(Socket.Error.Reason.Accept))

      val address = Universal.cast[jn.InetSocketAddress](packet.getSocketAddress.nn)

      Packet
        ( Array.unsafeFrozen(array.take(packet.getLength)),
          senderOf(address),
          Port.unsafe[Udp](address.getPort) )

    def reply(binding: UdpBinding, sender: Ipv4 | Ipv6, port: Udp.Port, data: Data)
    :   Unit raises Socket.Error =

      try binding.socket.send(datagram(data, inetAddress(sender), port.number))
      catch case _: ji.IOException => abort(Socket.Error(Socket.Error.Reason.Transmit))

    def unbind(binding: UdpBinding): Unit = binding.socket.close()

    //── Multicast group membership (`Multicast`) ───────────────────────────────────────────────
    def joinMulticast
      ( multicast: Multicast, interfaces: List[NetworkInterface], options: List[Socket.Option] )
    :   MulticastBinding =

      val group = inetAddress(multicast.group)

      val family =
        if group.isInstanceOf[jn.Inet4Address] then jn.StandardProtocolFamily.INET
        else jn.StandardProtocolFamily.INET6

      val channel = jnc.DatagramChannel.open(family).nn
      val yes: java.lang.Boolean = Boolean.box(true)

      // Reuse is the design, not an option: several subscribers on one host share the port.
      channel.setOption(jn.StandardSocketOptions.SO_REUSEADDR, yes)

      if channel.supportedOptions.nn.contains(jn.StandardSocketOptions.SO_REUSEPORT)
      then channel.setOption(jn.StandardSocketOptions.SO_REUSEPORT, yes)

      configure(channel, options)
      channel.bind(jn.InetSocketAddress(multicast.port.number))

      // The wildcard join picks one interface arbitrarily (and unreliably on macOS), so the
      // group is joined on each interface by name — each interface that has an address of the
      // group's family, since the OS refuses the others; one it refuses anyway is left out.
      val suitable = interfaces.filter: nic =>
        if group.isInstanceOf[jn.Inet4Address] then nic.ipv4 != Nil else nic.ipv6 != Nil

      val nics = interfacesOf(suitable).filter: nic =>
        try
          channel.join(group, nic)
          true
        catch case _: ji.IOException => false

      MulticastBinding(channel, group, multicast.port.number, nics, datagramSize(options))

    def receiveMulticast(binding: MulticastBinding): Packet raises Socket.Error =
      val buffer = ByteBuffer.allocate(binding.datagramSize).nn

      // The channel is blocking, so `receive` yields a sender rather than `null`.
      val source =
        try Universal.cast[jn.InetSocketAddress](binding.channel.receive(buffer).nn)
        catch case _: ji.IOException => abort(Socket.Error(Socket.Error.Reason.Accept))

      buffer.flip()
      val array = Array.allocate[Byte](buffer.remaining)
      buffer.get(array.raw)
      Packet(Array.freeze(array), senderOf(source), Port.unsafe[Udp](source.getPort))

    def sendGroup(binding: MulticastBinding, data: Data): Unit raises Socket.Error =
      val bytes = Array.unsafeJvm(data)

      // An IPv6 link-local group needs the interface as its scope, or there is no route to it.
      def destination(nic: jn.NetworkInterface): jn.InetSocketAddress =
        val address = binding.group.absolve match
          case ipv6: jn.Inet6Address => jn.Inet6Address.getByAddress(null, ipv6.getAddress, nic).nn
          case other                 => other

        jn.InetSocketAddress(address, binding.port)

      try binding.mutex:
        binding.interfaces.each: nic =>
          binding.channel.setOption(jn.StandardSocketOptions.IP_MULTICAST_IF, nic)
          binding.channel.send(ByteBuffer.wrap(bytes), destination(nic))
      catch case _: ji.IOException => abort(Socket.Error(Socket.Error.Reason.Transmit))

    def sendTo(binding: MulticastBinding, destination: Ipv4 | Ipv6, port: Udp.Port, data: Data)
    :   Unit raises Socket.Error =

      val target = jn.InetSocketAddress(inetAddress(destination), port.number)

      try binding.mutex(binding.channel.send(ByteBuffer.wrap(Array.unsafeJvm(data)), target))
      catch case _: ji.IOException => abort(Socket.Error(Socket.Error.Reason.Transmit))

    // Closing the channel drops its memberships and unblocks a pending receive.
    def leaveMulticast(binding: MulticastBinding): Unit = binding.channel.close()

    //── One-shot datagram exchange ─────────────────────────────────────────────────────────────
    def exchangeUdp
      ( endpoint:  Endpoint[Udp.Port],
        interface: Optional[MacAddress],
        options:   List[Socket.Option],
        data:      Data )
    :   Packet raises Socket.Error =

      val courier = routeUdp(endpoint, interface, options)

      try
        try courier.socket.send(datagram(data, courier.address, courier.port))
        catch case _: ji.IOException => abort(Socket.Error(Socket.Error.Reason.Transmit))

        receiveFrom(courier.socket, datagramSize(options))

      finally courier.socket.close()

    //── Request/response exchange (`Serviceable`) ──────────────────────────────────────────────
    def dialTcp
      ( endpoint:  Endpoint[Tcp.Port],
        interface: Optional[MacAddress],
        options:   List[Socket.Option] )
    :   ClientExchange raises Socket.Error =

      val socket =
        try
          interface.let(interfaceFor(_)).let(bindAddress(_)).let: local =>
            jn.Socket(jn.InetAddress.getByName(endpoint.remote), endpoint.port.number, local, 0)

          . or(jn.Socket(jn.InetAddress.getByName(endpoint.remote), endpoint.port.number))
        catch case error: ji.IOException => abort(Socket.Error(connectReason(error)))

      configure(socket, options)
      ClientExchange.Tcp(socket)

    def dialTcpPort(port: Tcp.Port, interface: Optional[MacAddress], options: List[Socket.Option])
    :   ClientExchange raises Socket.Error =

      val socket =
        try
          interface.let(interfaceFor(_)).let(bindAddress(_)).let: local =>
            jn.Socket(jn.InetAddress.getLocalHost.nn, port.number, local, 0)

          . or(jn.Socket(jn.InetAddress.getLocalHost.nn, port.number))
        catch case error: ji.IOException => abort(Socket.Error(connectReason(error)))

      configure(socket, options)
      ClientExchange.Tcp(socket)

    def dialDomain(address: Uds, options: List[Socket.Option])
    :   ClientExchange raises Socket.Error =

      val socketAddress = jn.UnixDomainSocketAddress.of(jnf.Path.of(address.address))
      val channel = jnc.SocketChannel.open(jn.StandardProtocolFamily.UNIX).nn
      configure(channel, options)

      try channel.connect(socketAddress)
      catch case error: ji.IOException => abort(Socket.Error(connectReason(error)))

      channel.configureBlocking(false)
      ClientExchange.Domain(channel)

    def request(exchange: ClientExchange, consume input: (Stream[Data] over Credit)^): Unit =
      exchange match
      case ClientExchange.Tcp(socket) =>
        val out = socket.getOutputStream.nn

        input.drain: region =>
          range =>
            val interval: Interval = range

            region.borrow(range)(out.write(_, _, _))
            out.flush()

      case ClientExchange.Domain(channel) =>
        input.drain: region =>
          range => channel.write(region.borrow(range)(ByteBuffer.wrap(_, _, _)))

        channel.shutdownOutput()

    def response(exchange: ClientExchange)
      ( using buffering: Buffering, tactic: Tactic[Truncation.Error] )
    :   (Stream[Data] over Credit)^{tactic, caps.any} =

      exchange match
        case ClientExchange.Tcp(socket) =>
          channelSource(jnc.Channels.newChannel(socket.getInputStream.nn).nn): () =>
            ()

        case ClientExchange.Domain(channel) =>
          channelSource(channel): () =>
            channel.shutdownInput()

    def hangUp(exchange: ClientExchange): Unit = exchange match
      case ClientExchange.Tcp(socket)     => socket.close()
      case ClientExchange.Domain(channel) => channel.close()

    //── Persistent duplex client (`Connectable`) ───────────────────────────────────────────────
    def duplexTcp
      ( endpoint:  Endpoint[Tcp.Port],
        interface: Optional[MacAddress],
        options:   List[Socket.Option] )
    :   Duplex raises Socket.Error =

      val address = jn.InetSocketAddress(endpoint.remote, endpoint.port.number)
      val channel = jnc.SocketChannel.open().nn
      channel.configureBlocking(true)
      configure(channel, options)

      try
        interface.let(interfaceFor(_)).let(bindAddress(_)).let: local =>
          channel.bind(jn.InetSocketAddress(local, 0))

        channel.connect(address)
      catch
        // A channel reports a name which did not resolve with an exception of its own, which is
        // not an `IOException`.
        case error: jnc.UnresolvedAddressException =>
          channel.close()
          abort(Socket.Error(Socket.Error.Reason.Dns))

        case error: ji.IOException =>
          channel.close()
          abort(Socket.Error(connectReason(error)))

      channelDuplex(channel)

    def duplexDomain(address: Uds, options: List[Socket.Option])
    :   Duplex raises Socket.Error =

      val socketAddress = jn.UnixDomainSocketAddress.of(jnf.Path.of(address.address))
      val channel = jnc.SocketChannel.open(jn.StandardProtocolFamily.UNIX).nn
      channel.configureBlocking(true)
      configure(channel, options)

      try channel.connect(socketAddress)
      catch case error: ji.IOException => abort(Socket.Error(connectReason(error)))

      channelDuplex(channel)

    //── Fire-and-forget datagram courier (`Routable`) ──────────────────────────────────────────
    def routeUdp
      ( endpoint:  Endpoint[Udp.Port],
        interface: Optional[MacAddress],
        options:   List[Socket.Option] )
    :   UdpCourier =

      val address = jn.InetAddress.getByName(endpoint.remote).nn
      val socket = jn.DatagramSocket()
      configure(socket, options)

      interface.let(interfaceFor(_)).let: nic =>
        socket.setOption(jn.StandardSocketOptions.IP_MULTICAST_IF, nic)

      UdpCourier(address, endpoint.port.number, socket)

    def routeUdpPort
      ( port: Udp.Port, interface: Optional[MacAddress], options: List[Socket.Option] )
    :   UdpCourier =

      val socket = jn.DatagramSocket()
      configure(socket, options)

      interface.let(interfaceFor(_)).let: nic =>
        socket.setOption(jn.StandardSocketOptions.IP_MULTICAST_IF, nic)

      UdpCourier(jn.InetAddress.getLocalHost.nn, port.number, socket)

    def dispatch(courier: UdpCourier, consume input: (Stream[Data] over Credit)^): Unit =
      val bytes = input.memoize

      courier.socket.send(datagram(bytes, courier.address, courier.port))

// Applies `Socket.Option`s to freshly-constructed sockets and resolves a `MacAddress` to a network
// interface. The Java socket kinds share no common Scala interface for `setOption`/`setSoTimeout`,
// so each is adapted to a small `Configurable` and the option-mapping is written once. Options a
// particular socket does not support are silently skipped (guarded by `supportedOptions`), which
// is the runtime backstop for socket-kind nuances within a transport (e.g. a server socket has no
// `TCP_NODELAY`).
private[coaxial] trait Configurable:
  def supported: ju.Set[jn.SocketOption[?]]
  def soTimeout(milliseconds: Int): Unit
  def option[value](socketOption: jn.SocketOption[value], value: value): Unit

  def set[value](socketOption: jn.SocketOption[value], value: value): Unit =
    if supported.contains(socketOption) then option(socketOption, value)

private[coaxial] def applyOptions(options: List[Socket.Option])(target: Configurable): Unit =
  import jn.StandardSocketOptions.*
  val yes: java.lang.Boolean = Boolean.box(true)

  options.each:
    case Socket.Option.ReuseAddress          => target.set(SO_REUSEADDR.nn, yes)
    case Socket.Option.ReusePort             => target.set(SO_REUSEPORT.nn, yes)
    case Socket.Option.NoDelay               => target.set(TCP_NODELAY.nn, yes)
    case Socket.Option.KeepAlive             => target.set(SO_KEEPALIVE.nn, yes)
    case Socket.Option.Broadcast             => target.set(SO_BROADCAST.nn, yes)
    case Socket.Option.MulticastLoop         => target.set(IP_MULTICAST_LOOP.nn, yes)
    case Socket.Option.MulticastHops(n)      => target.set(IP_MULTICAST_TTL.nn, Int.box(n))
    case Socket.Option.DatagramSize(_)       => ()  // consumed by the backend's receive
    case Socket.Option.ReceiveBuffer(n)      => target.set(SO_RCVBUF.nn, Int.box(n))
    case Socket.Option.SendBuffer(n)         => target.set(SO_SNDBUF.nn, Int.box(n))
    case Socket.Option.TrafficClass(n)       => target.set(IP_TOS.nn, Int.box(n))
    case Socket.Option.Linger(seconds)       => target.set(SO_LINGER.nn, Int.box(seconds.or(-1)))
    case Socket.Option.Timeout(milliseconds) => target.soTimeout(milliseconds)

private[coaxial] def configure(channel: jnc.NetworkChannel, options: List[Socket.Option]): Unit =
  applyOptions(options):
    new Configurable:
      def supported: ju.Set[jn.SocketOption[?]] = channel.supportedOptions.nn
      def soTimeout(milliseconds: Int): Unit = ()  // not meaningful for a (selectable) channel

      def option[value](socketOption: jn.SocketOption[value], value: value): Unit =
        channel.setOption(socketOption, value)

private[coaxial] def configure(socket: jn.Socket, options: List[Socket.Option]): Unit =
  applyOptions(options):
    new Configurable:
      def supported: ju.Set[jn.SocketOption[?]] = socket.supportedOptions.nn
      def soTimeout(milliseconds: Int): Unit = socket.setSoTimeout(milliseconds)

      def option[value](socketOption: jn.SocketOption[value], value: value): Unit =
        socket.setOption(socketOption, value)

private[coaxial] def configure(socket: jn.ServerSocket, options: List[Socket.Option]): Unit =
  applyOptions(options):
    new Configurable:
      def supported: ju.Set[jn.SocketOption[?]] = socket.supportedOptions.nn
      def soTimeout(milliseconds: Int): Unit = socket.setSoTimeout(milliseconds)

      def option[value](socketOption: jn.SocketOption[value], value: value): Unit =
        socket.setOption(socketOption, value)

private[coaxial] def configure(socket: jn.DatagramSocket, options: List[Socket.Option]): Unit =
  applyOptions(options):
    new Configurable:
      def supported: ju.Set[jn.SocketOption[?]] = socket.supportedOptions.nn
      def soTimeout(milliseconds: Int): Unit = socket.setSoTimeout(milliseconds)

      def option[value](socketOption: jn.SocketOption[value], value: value): Unit =
        socket.setOption(socketOption, value)

// Resolves a `MacAddress` to the local network interface whose hardware address matches, if any.
private[coaxial] def interfaceFor(mac: MacAddress): Optional[jn.NetworkInterface] =
  val target: scala.Array[Byte] =
    scala.Array(mac.byte0, mac.byte1, mac.byte2, mac.byte3, mac.byte4, mac.byte5).map(_.toByte)

  def recur(interfaces: ju.Enumeration[jn.NetworkInterface]): Optional[jn.NetworkInterface] =
    if !interfaces.hasMoreElements then Unset else
      val nic = interfaces.nextElement.nn
      val hardware = nic.getHardwareAddress

      if hardware != null && ju.Arrays.equals(hardware, target) then nic else recur(interfaces)

  recur(jn.NetworkInterface.getNetworkInterfaces.nn)

// Picks a bind address from a resolved interface, preferring an IPv4 address.
private[coaxial] def bindAddress(nic: jn.NetworkInterface): Optional[jn.InetAddress] =
  def recur(addresses: ju.Enumeration[jn.InetAddress], fallback: Optional[jn.InetAddress])
  :   Optional[jn.InetAddress] =

    if !addresses.hasMoreElements then fallback else
      val address = addresses.nextElement.nn

      if address.isInstanceOf[jn.Inet4Address] then address
      else recur(addresses, fallback.or(address))

  recur(nic.getInetAddresses.nn, Unset)

// Wraps a blocking `InputStream`/`OutputStream` pair — the shape a socket that has no
// `SocketChannel` exposes (e.g. an `SSLSocket`). `shutdown` closes the underlying
// resource. The read side blocks in `read` and copies each fill; EOF (`-1`) ends the
// stream. The stream/write shape mirrors `channelDuplex` and `Serviceable`'s socket path.
// `shutdown` is a pure function: its closures hold only untracked OS resources (like
// `channelDuplex`'s socket), so the `Duplex` remains capture-free under capture checking.
def streamsDuplex
  ( in: ji.InputStream, out: ji.OutputStream, negotiated: Optional[Text] = Unset )
  ( shutdown: () -> Unit )
:   Duplex =

  new Duplex:
    override def alpnProtocol: Optional[Text] = negotiated

    // Reads directly into the endpoint's own buffer; EOF (`-1`) ends the stream.
    def source(using buffering: Buffering): (Stream[Data] over Credit)^ =
      new Stream[Data]:
        type Transport = Credit

        private val capacity: Int = buffering.capacity(Substrate.Bytes)
        private val storage: scala.Array[Byte] = new scala.Array[Byte](capacity)
        private var start0: Int = 0
        private var limit0: Int = 0
        private var ended: Boolean = false

        protected def storage0: AnyRef = Universal.cast[AnyRef](storage)
        def start: Int = start0
        def limit: Int = limit0
        update def skip(count: Int): Unit = start0 += count

        update def refill(demand: Credit): Optional[Int] =
          if limit0 > start0 then limit0 - start0
          else if ended then Unset
          else
            val granted = summon[Credit is Regulation].grant(demand)

            if granted == 0 then 0 else
              start0 = 0
              limit0 = 0

              in.read(storage, 0, capacity.min(granted)) match
                case -1 =>
                  ended = true
                  Unset

                case 0 =>
                  refill(demand)

                case count =>
                  limit0 = count
                  count

    def send(consume data: (Stream[Data] over Credit)^): Unit =
      data.drain: region =>
        range =>
          val interval: Interval = range

          region.borrow(range)(out.write(_, _, _))
          out.flush()

    def close(): Unit = shutdown()

// Wraps a blocking `SocketChannel` (TCP or Unix-domain). The read side fills a
// reusable buffer and blocks in `read`; EOF (`-1`) terminates the stream.
private[coaxial] def channelDuplex(socketChannel: jnc.SocketChannel): Duplex = new Duplex:
  def send(consume data: (Stream[Data] over Credit)^): Unit =
    data.drain: region =>
      range =>
        val interval: Interval = range

        val out = region.borrow(range)(ByteBuffer.wrap(_, _, _).nn)

        while out.hasRemaining do socketChannel.write(out)

  def close(): Unit = socketChannel.close()

  // Reads directly into the endpoint's buffer, allocation-free.
  def source(using buffering: Buffering): (Stream[Data] over Credit)^ =
    new Stream[Data]:
      type Transport = Credit

      private val capacity: Int = buffering.capacity(Substrate.Bytes)
      private val storage: scala.Array[Byte] = new scala.Array[Byte](capacity)
      private val wrapped: ByteBuffer = ByteBuffer.wrap(storage).nn
      private var start0: Int = 0
      private var limit0: Int = 0
      private var ended: Boolean = false

      protected def storage0: AnyRef = Universal.cast[AnyRef](storage)
      def start: Int = start0
      def limit: Int = limit0
      update def skip(count: Int): Unit = start0 += count

      update def refill(demand: Credit): Optional[Int] =
        if limit0 > start0 then limit0 - start0
        else if ended then Unset
        else
          val granted = summon[Credit is Regulation].grant(demand)

          if granted == 0 then 0 else
            start0 = 0
            limit0 = 0
            wrapped.clear()
            wrapped.limit(capacity.min(granted))

            socketChannel.read(wrapped) match
              case -1 =>
                ended = true
                Unset

              case 0 =>
                refill(demand)

              case count =>
                limit0 = count
                count

// The `Bind.Error` for a failure to bind, classified by the JDK's exception and message.
private[coaxial] def bindReason(error: ji.IOException): Bind.Error.Reason =
  val message: String = error.getMessage match
    case null          => ""
    case text: String  => text

  if Primitive.contains(message, "Permission denied") then Bind.Error.Reason.PermissionDenied
  else if Primitive.contains(message, "in use") then Bind.Error.Reason.PortInUse
  else Bind.Error.Reason.AddressUnavailable

// The `Socket.Error` for a failure to connect, classified by the JDK's exception and message.
private[coaxial] def connectReason(error: ji.IOException): Socket.Error.Reason = error match
  case _: jn.UnknownHostException   => Socket.Error.Reason.Dns
  case _: jn.SocketTimeoutException => Socket.Error.Reason.Timeout

  case _: jn.ConnectException =>
    val message: String = error.getMessage match
      case null          => ""
      case text: String  => text

    if Primitive.contains(message, "refused") then Socket.Error.Reason.Refused
    else if Primitive.contains(message, "timed out") then Socket.Error.Reason.Timeout
    else Socket.Error.Reason.Connect

  case _ =>
    Socket.Error.Reason.Connect
