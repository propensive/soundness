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
package phalanx

import anticipation.*
import gossamer.*
import prepositional.*
import xenophile.*

// OpenCL, as much of it as a loop on a device needs, called through Xenophile's typed C
// navigation: the prototypes in `/phalanx/opencl.h` are read as this compiles, and each call
// is a Panama downcall. A handle is an `Address`, and so is every pointer to memory which a
// call fills or reads, which is the caller's to provide.
private[phalanx] object OpenCl:
  // Whether there is a library to call. It is looked for once, when the first device is asked
  // for.
  val found: Boolean =
    try
      ForeignLibrary.register
        ( t"/System/Library/Frameworks/OpenCL.framework/OpenCL",
          t"libOpenCL.so.1",
          t"libOpenCL.so",
          t"OpenCL.dll" )

      true
    catch case _: IllegalArgumentException => false

  private given interface: (Interface in Native at "/phalanx/opencl.h") =
    Interface[Native]("/phalanx/opencl.h")

  // The kinds of device which `devices` may be asked for; the access a buffer gives, and that
  // its memory is the caller's; the access a mapping asks for; and the name of a program's
  // build log.
  inline val Gpus = 4L
  inline val Every = 0xffffffffL
  inline val ReadWrite = 1L
  inline val HostMemory = 8L
  inline val ReadOnly = 4L
  inline val Copied = 32L
  inline val Reading = 1L
  inline val Writing = 2L
  inline val BuildLog = 0x1183

  def platforms(entries: Int, platforms: Address, count: Address): Int =
    Foreign["library", Native].clGetPlatformIDs(entries, platforms, count).call[Int]()

  def devices(platform: Address, kind: Long, entries: Int, devices: Address, count: Address): Int =
    Foreign["library", Native].clGetDeviceIDs(platform, kind, entries, devices, count).call[Int]()

  def context(devices: Address, status: Address): Address =
    Foreign["library", Native]
    . clCreateContext(Address.Null, 1, devices, Address.Null, Address.Null, status)
    . call[Address]()

  def queue(context: Address, device: Address, status: Address): Address =
    Foreign["library", Native].clCreateCommandQueue(context, device, 0L, status).call[Address]()

  def program(context: Address, strings: Address, status: Address): Address =
    Foreign["library", Native]
    . clCreateProgramWithSource(context, 1, strings, Address.Null, status)
    . call[Address]()

  def build(program: Address, devices: Address): Int =
    Foreign["library", Native]
    . clBuildProgram(program, 1, devices, t"", Address.Null, Address.Null)
    . call[Int]()

  def log(program: Address, device: Address, size: Long, value: Address): Int =
    Foreign["library", Native]
    . clGetProgramBuildInfo(program, device, BuildLog, size, value, Address.Null)
    . call[Int]()

  def kernel(program: Address, name: Text, status: Address): Address =
    Foreign["library", Native].clCreateKernel(program, name, status).call[Address]()

  def buffer(context: Address, size: Long, host: Address, status: Address): Address =
    Foreign["library", Native]
    . clCreateBuffer(context, ReadWrite | HostMemory, size, host, status)
    . call[Address]()

  // A buffer which begins as a copy of the memory at `host`, and is only read.
  def constant(context: Address, size: Long, host: Address, status: Address): Address =
    Foreign["library", Native]
    . clCreateBuffer(context, ReadOnly | Copied, size, host, status)
    . call[Address]()

  def argument(kernel: Address, index: Int, size: Long, value: Address): Int =
    Foreign["library", Native].clSetKernelArg(kernel, index, size, value).call[Int]()

  def enqueue(queue: Address, kernel: Address, size: Address): Int =
    val none: Address = Address.Null

    Foreign["library", Native]
    . clEnqueueNDRangeKernel(queue, kernel, 1, none, size, none, 0, none, none)
    . call[Int]()

  def map(queue: Address, buffer: Address, access: Long, size: Long, status: Address): Address =
    val none: Address = Address.Null

    Foreign["library", Native]
    . clEnqueueMapBuffer(queue, buffer, 1, access, 0L, size, 0, none, none, status)
    . call[Address]()

  def unmap(queue: Address, buffer: Address, mapped: Address): Int =
    Foreign["library", Native]
    . clEnqueueUnmapMemObject(queue, buffer, mapped, 0, Address.Null, Address.Null)
    . call[Int]()

  def finish(queue: Address): Int = Foreign["library", Native].clFinish(queue).call[Int]()

  def releaseBuffer(buffer: Address): Int =
    Foreign["library", Native].clReleaseMemObject(buffer).call[Int]()

  def releaseKernel(kernel: Address): Int =
    Foreign["library", Native].clReleaseKernel(kernel).call[Int]()

  def releaseProgram(program: Address): Int =
    Foreign["library", Native].clReleaseProgram(program).call[Int]()

  def releaseQueue(queue: Address): Int =
    Foreign["library", Native].clReleaseCommandQueue(queue).call[Int]()

  def releaseContext(context: Address): Int =
    Foreign["library", Native].clReleaseContext(context).call[Int]()
