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
package quantitative

import soundness.*

import scala.language.strictEquality

given decimalizer: Decimalizer = Decimalizer(3)

object Tests extends Suite("units", m"Quantitative Tests"):
  // `Hour`/`Minute` are no longer Quantitative unit values (those names are now aviation radices);
  // the tests still want them as physical quantities, so define them locally.
  val Hour: Quantity[Hours[1]] = Quantity(1.0)
  val Minute: Quantity[Minutes[1]] = Quantity(1.0)

  def run(): Unit =
    suite(m"Arithmetic tests"):
      test(m"Add two distances"):
        Metre + Metre*2.0
      . assert(_ == Metre*3)

      test(m"Multiply two different units"):
        2*Second * 3*Metre
      . assert(_ == 6*Metre*Second)

      test(m"Invert a quantity"):
        (2*Metre/Second).invert
      . assert(_ == 0.5*Second/Metre)

      test(m"Divide a double by a quantity"):
        Quantity(1)/(2*Metre/Second)
      . assert(_ == 0.5*Second/Metre)

    suite(m"Formulae over abstract units"):
      test(m"A generic formula computes a distance in metres"):
        Probes.motion(3*Metre/Second, 2*Second, 8*Metre/(Second*Second))
      . assert(_ == 22*Metre)

      test(m"A generic formula keeps the units it is called with"):
        val fallen: Quantity[Feet[1]] =
          Probes.motion(3*Foot/Second, 2*Second, 8*Foot/(Second*Second))

        fallen
      . assert(_ == 22*Foot)

      test(m"A generic formula rejects inconsistent units"):
        demilitarize:
          Probes.motion(3*Metre, 2*Second, 8*Metre/(Second*Second))
      . assert(!_.nil)

    suite(m"Compile errors"):
      test(m"Cannot add quantities of different units"):
        demilitarize:
          Metre + 2*Second
      . assert(!_.nil)

      test(m"Cannot specify a quantity with a double value"):
        demilitarize:
          val x: Quantity[Metres[1]] = 10.0
      . assert(!_.nil)

      test(m"Specify a quantity"):
        case class Speed(value: Quantity[Metres[1] & Hours[-1]])
        Speed(10*Kilo(Metre)/Hour)

      . assert()

      test(m"Cannot subtract quantities of different units"):
        demilitarize:
          Metre - 2*Second
        .map(_.message)
      . assert(_ == List("the left operand represents distance, but the right operand represents time; these are incompatible physical quantities"))

      test(m"Add two different units"):
        demilitarize:
          Second*2 + Metre*3.0
        .map(_.message)
      . assert(_.has(t"the left operand represents time, but the right operand represents distance; these are incompatible physical quantities"))

      test(m"Units cancel out"):
        demilitarize:
          (20*Metre*Second)/(Metre*Second): Double
        .map(_.message)
      . assert(_.nil)

      test(m"Principal units are preferred"):
        demilitarize:
          val x = 2*Metre
          val y = 3*Foot
          val z: Quantity[Metres[2]] = x*y
      . assert(_.nil)

      test(m"Non-principal units are not preferred"):
        demilitarize:
          val x = 2*Metre
          val y = 3*Foot
          val z: Quantity[Feet[2]] = x*y
      . assert(!_.nil)

      test(m"Units of different dimension cannot be added"):
        demilitarize:
          2*Metre + 2*Joule
        .map(_.message)
      . assert(_ == List("the left operand represents distance, but the right operand represents energy; these are incompatible physical quantities"))

      test(m"Different dimensions are incomparable"):
        demilitarize:
          7*Metre >= 2*Kilo(Gram)
        .map(_.message)
      . assert(_ == List("the left operand represents distance, but the right operand represents mass; these are incompatible physical quantities"))

      test(m"Different powers of the same dimension are incomparable"):
        demilitarize:
          7*Metre >= 2*Metre*Metre
        .map(_.message)
      . assert(_ == List("the left operand represents distance, but the right operand represents area; these are incompatible physical quantities"))

      test(m"Same-dimension units found equal"):
        Mile === 1760*Yard

      . assert(_ == true)

      test(m"Same-dimension units found unequal"):
        Mile === Inch

      . assert(_ == false)

      test(m"Units of different measures cannot be compared"):
        demilitarize:
          Mile === Joule

        . map(_.message)
      . assert(_ == List("the left operand represents distance, but the right operand represents energy; these are incompatible physical quantities"))

    suite(m"Automatic conversions"):
      test(m"Auto-conversion on RHS in multiplication"):
        val x = 2*Metre
        val y = 3*Foot
        x*y
      . assert(_ == 1.8288000000000002*Metre*Metre)

      test(m"Auto-conversion on LHS in multiplication"):
        val x = 2*Metre
        val y = 3*Foot
        y*x
      . assert(_ == 1.8288000000000002*Metre*Metre)

      test(m"Conversions are applied automatically in division"):
        val x = 2*Metre*Metre
        val y = 3*Foot
        x/y
      . assert(_ == 2.187226596675415*Metre)

      test(m"Conversions are applied automatically to LHS in division"):
        val x = 2*Metre
        val y = 3*Foot*Foot
        y/x
      . assert(_ === 0.13935456000000002*Metre)

      test(m"Mixed units of the same dimension can be added"):
        2*Metre + 2*Foot
      . assert(_ == 2.6096*Metre)

      test(m"Mixed units of the same dimension can be subtracted"):
        2*Metre - 2*Foot
      . assert(_ == 1.3904*Metre)

      test(m"Mixed units of the same type can be added (reverse order)"):
        2*Foot + 2*Metre
      . assert(_ == 2.6096*Metre)

    suite(m"Normalization tests"):
      test(m"Normalize minutes as seconds"):
        (60*Second).normalize[Minutes[1]]
      . assert(_ == Minute)

      test(m"Normalize hours as seconds"):
        (2*Hour).normalize[Seconds[1]]
      . assert(_ == 7200*Second)

      test(m"Normalize inches as metres"):
        (1*Inch).normalize[Metres[1]]
      . assert(_ == 0.0254*Metre)

    suite(m"Metric prefixes"):
      test(m"Metric kilo prefix multiplies by 10^3"):
        15*Kilo(Metre)
      . assert(_ == 15000*Metre)

      test(m"Metric mega prefix multiplies by 10^6"):
        15*Mega(Metre)
      . assert(_ == 15000000*Metre)

      test(m"Metric giga prefix multiplies by 10^9"):
        15*Giga(Metre)
      . assert(_ == 15000000000.0*Metre)

      test(m"Metric kibi prefix multiplies by 2^10"):
        10*Kibi(Metre)
      . assert(_ == 10240*Metre)

      test(m"Metric mebi prefix multiplies by 2^20"):
        10*Mebi(Metre)
      . assert(_ == (1024*1024*10)*Metre)

      test(m"Metric milli prefix multiplies by 10^-3"):
        1.5*Milli(Metre)
      . assert(_ == 0.0015*Metre)

      test(m"Metric micro prefix multiplies by 10^-6"):
        1.5*Micro(Metre)
      . assert(_ == 0.0000015*Metre)

      test(m"Metric nano prefix multiplies by 10^-9"):
        2.5*Nano(Metre)
      . assert(_ == 0.0000000025*Metre)

    suite(m"Explicit conversion tests"):
      test(m"Convert feet to metres"):
        (3*Foot).convert[Metres]
      . assert(_ == 0.9144000000000001*Metre)

      test(m"Convert metres to feet"):
        (3*Metre).convert[Feet]
      . assert(_ == 9.842519685039369*Foot)

      test(m"Convert m² to ft²"):
        (π*Metre*Metre).convert[Feet]
      . assert(_ === 33.815821889033906*Foot*Foot +/- 0.000000001*Foot*Foot)

      test(m"Conversion to units of an absent dimension does not compile"):
        demilitarize((3*Metre).convert[Seconds]).map(_.message)
      . assert(_ == List(t"a quantity of distance cannot be converted to units of time"))

      test(m"Conversion converts only the dimension the units measure"):
        (9.0*Metre/Second).convert[Feet]
      . assert(_ === 29.527559055118108*Foot/Second +/- 0.000000001*Foot/Second)

    suite(m"Inequalities"):
      test(m"6ft < 2m"):
        6*Foot < 2*Metre
      . assert(_ == true)

      test(m"6ft <= 2m"):
        6*Foot < 2*Metre
      . assert(_ == true)

      test(m"7ft > 2m"):
        7*Foot > 2*Metre
      . assert(_ == true)

      test(m"7ft >= 2m"):
        7*Foot >= 2*Metre
      . assert(_ == true)

      test(m"9ft² < 1m²"):
        9*Foot*Foot < Metre*Metre
      . assert(_ == true)

      test(m"10ft² < 1m²"):
        10*Foot*Foot < Metre*Metre
      . assert(_ == true)

      test(m"11ft² > 1m²"):
        11*Foot*Foot > Metre*Metre
      . assert(_ == true)

    suite(m"CGS units and constants"):
      def close(expected: Double)(actual: Double): Boolean =
        Math.abs(actual/expected - 1.0) < 1e-9

      test(m"A newton is a hundred thousand dynes"):
        ((1.0*Newton)/(1.0*Dyne))
      . assert(close(1e5))

      test(m"A joule is ten million ergs"):
        ((1.0*Joule)/(1.0*Erg))
      . assert(close(1e7))

      test(m"A tesla is ten thousand gauss"):
        ((1.0*Tesla)/(1.0*Gauss))
      . assert(close(1e4))

      test(m"A poise is a tenth of a pascal-second"):
        ((1.0*Poise)/(1.0*Pascal*Second))
      . assert(close(0.1))

      test(m"A kayser is a hundred per metre"):
        ((1.0*Kayser)*(1.0*Metre))
      . assert(close(100.0))

      test(m"The Boltzmann constant is of the order of 10⁻²³"):
        (constants.BoltzmannConstant/(1.0*Joule/Kelvin))
      . assert(close(1.380649e-23))

      test(m"The magnetic constant is the CODATA 2022 value"):
        (constants.MagneticConstant/(1.0*Newton/(Ampere*Ampere)))
      . assert(close(1.25663706127e-6))

      test(m"The electric and magnetic constants give the speed of light"):
        val electric: Double = constants.ElectricConstant/(1.0*Farad/Metre)
        val magnetic: Double = constants.MagneticConstant/(1.0*Newton/(Ampere*Ampere))
        val light: Double = constants.SpeedOfLightInVacuum/(1.0*Metre/Second)
        electric*magnetic*light*light
      . assert(close(1.0))

      test(m"The impedance of vacuum is the magnetic constant times c"):
        val magnetic: Double = constants.MagneticConstant/(1.0*Newton/(Ampere*Ampere))
        (constants.CharacteristicImpedanceOfVacuum/(1.0*Ohm))/(magnetic*299792458.0)
      . assert(close(1.0))

      test(m"An emu is a thousandth of an ampere square metre"):
        ((1.0*Emu)/(1.0*Ampere*Metre*Metre))
      . assert(close(1e-3))

      test(m"4π oersteds are a thousand amperes per metre"):
        ((4*Math.PI*Oersted)/(1.0*Ampere/Metre))
      . assert(close(1000.0))

      test(m"4π gilberts are ten amperes"):
        ((4*Math.PI*Gilbert)/(1.0*Ampere))
      . assert(close(10.0))

    suite(m"Imperial units"):
      def close(expected: Double)(actual: Double): Boolean =
        Math.abs(actual/expected - 1.0) < 1e-9

      test(m"Fourteen pounds are a stone"):
        ((14.0*Pound).convert[Stones]/Stone)
      . assert(close(1.0))

      test(m"Sixteen ounces are a pound"):
        ((16.0*Ounce).convert[Pounds]/Pound)
      . assert(close(1.0))

      test(m"Seven thousand grains are a pound"):
        ((7000.0*Grain).convert[Pounds]/Pound)
      . assert(close(1.0))

      test(m"A pound is exactly 0.45359237 kilograms"):
        ((1.0*Pound).convert[Kilograms]/Kilo(Gram))
      . assert(close(0.45359237))

      test(m"A light-year is 9460730472580800 metres"):
        ((1.0*Lightyear).convert[Metres]/Metre)
      . assert(close(9460730472580800.0))

    suite(m"Rendering tests"):
      test(m"Show a value in metres"):
        (7.567*Metre).show
      . assert(_ == t"7.57 m")

      test(m"Show a value in square metres"):
        (1.4*Metre*Metre).show
      . assert(_ == t"1.40 m²")

      test(m"Show a value in metres per second"):
        (8.54*Metre/Second).show
      . assert(_ == t"8.54 m·s¯¹")

      test(m"Show a value in kilometres per second"):
        (8.54*Kilo(Metre)/Second).show
      . assert(_ == t"8.54×10³ m·s¯¹")

      test(m"Show a value in kilograms"):
        (10.4*Kilo(Gram)/Second).show
      . assert(_ == t"10.4 kg·s¯¹")

      test(m"Show the speed of light"):
        constants.SpeedOfLightInVacuum.show
      . assert(_ == t"3.00×10⁸ m·s¯¹")

      test(m"Show Planck's constant"):
        constants.PlanckConstant.show
      . assert(_ == t"6.63×10¯³⁴ m²·kg·s¯¹")

      test(m"Show an energy using custom units"):
        (45*Joule).show
      . assert(_ == t"45.0 J")

      test(m"Show a force in Newtons"):
        (100*Newton).show
      . assert(_ == t"100 N")

      test(m"Show a mass in tons"):
        (2*Ton).show
      . assert(_ == t"2.00 ton")

      test(m"Show a time in sidereal days"):
        Quantity[SiderealDays[1]](1.5).show
      . assert(_ == t"1.50 sd")

    suite(m"Quantity descriptions"):
      test(m"describe a base dimension"):
        Metre.dimension
      . assert(_ == t"distance")

      test(m"describe a compound dimension"):
        (Metre/Second).dimension
      . assert(_ == t"velocity")

      test(m"describe a complex compound dimension"):
        (Foot*Foot*Kilo(Gram)/(Second*Second*Mole)).dimension
      . assert(_ == t"chemical potential")

      test(m"describe a capacitance"):
        Farad.dimension
      . assert(_ == t"capacitance")

      test(m"describe an absement"):
        (Metre*Second).dimension
      . assert(_ == t"absement")

    suite(m"Quantifiability tests"):
      case class Pts(value: Double)
      given Quantifiable[Pts, Inches[1]] = pts => (Inch*pts.value)/72.0

      test(m"quantify a distance less than inch"):
        Pts(71).quantify < Inch
      . assert(_ == true)

      test(m"quantify a distance more than inch"):
        Pts(73).quantify > Inch
      . assert(_ == true)

    suite(m"Offset quantities"):
      test(m"Get Celsius value"):
        import temperatureScales.celsiusScale
        (zero[Temperature] + 300*Kelvin).show
      . assert(_ == t"26.9 °C")

      test(m"Get Fahrenheit value"):
        import temperatureScales.fahrenheitScale
        (zero[Temperature] + 300*Kelvin).show
      . assert(_ == t"80.3 °F")

      test(m"Extract a Celsius reading"):
        Celsius(30.0) match
          case Celsius(degrees) => degrees
      . assert(degrees => Math.abs(degrees - 30.0) < 1e-9)

      test(m"Extract a Fahrenheit reading"):
        Celsius(100.0) match
          case Fahrenheit(degrees) => degrees
      . assert(degrees => Math.abs(degrees - 212.0) < 1e-9)

      test(m"Create Celsius value"):
        import temperatureScales.celsiusScale
        Celsius(30).show
      . assert(_ == t"30.0 °C")

      test(m"Create Fahrenheit value"):
        import temperatureScales.fahrenheitScale
        Fahrenheit(30).show
      . assert(_ == t"30.0 °F")

      test(m"Check stored Celsius value"):
        Universal.toString(Celsius(30)).show
      . assert(_ == t"303.15")

      test(m"Check stored Fahrenheit value"):
        Universal.toString(Fahrenheit(32)).show
      . assert(_ == t"273.15")

      test(m"Convert Fahrenheit value to Kelvin"):
        (Fahrenheit(0) - zero[Temperature]).convert[Kelvins].show
      . assert(_ == t"255 K")

      test(m"Convert Fahrenheit value to Rankine"):
        (Fahrenheit(100) - zero[Temperature]).convert[Rankines].show
      . assert(_ == t"560 °R")

      test(m"Convert Fahrenheit directly to Celsius"):
        import temperatureScales.celsiusScale
        Fahrenheit(100).show
      . assert(_ == t"37.8 °C")

      test(m"Add a Rankine quantity to a Temperature"):
        import temperatureScales.kelvinScale
        // (9*Kelvin).convert[Rankines] is 16.2 R, equivalent to 9 K
        (zero[Temperature] + (9.0*Kelvin).convert[Rankines]).show
      . assert(_ == t"9.00 K")

      test(m"Subtract a Rankine quantity from a Temperature"):
        import temperatureScales.kelvinScale
        ((zero[Temperature] + 20.0*Kelvin) - (9.0*Kelvin).convert[Rankines]).show
      . assert(_ == t"11.0 K")

    suite(m"Aggregation tests"):
      test(m"Total some values"):
        List(1*Second, 2*Second, 3*Second).total
      . assert(_ == 6*Second)

      test(m"Average some values"):
        List(1*Second, 2*Second, 3*Second).mean
      . assert(_.lay(false)(_ == 2*Second))

      test(m"Variance of some values"):
        List(1*Second, 2*Second, 3*Second).variance
      . assert(_.lay(false)(_ == (2/3.0)*Second*Second))

      test(m"Standard deviation of some values"):
        List(1*Second, 2*Second, 3*Second).std
      . assert(_.lay(false)(_ == (2/3.0).sqrt*Second))

    suite(m"Prefix-scaled rendering"):
      sealed trait Information extends Dimension
      sealed trait Bytes[Power <: Nat] extends Units[Power, Information]
      val Byte: MetricUnit[Bytes[1]] = MetricUnit(1.0)
      given byteDesignation: Designation[Bytes[1]] = () => t"B"

      test(m"Without `Prefixes` in scope, falls back to raw rendering"):
        (5000*Byte).show
      . assert(_ == t"5.00×10³ B")

      test(m"SI prefix scales 5000 B to kB"):
        given Prefixes on Bytes[1] = Prefixes(List(Kilo, Mega, Giga, Tera))
        (5000*Byte).show
      . assert(_ == t"5.00 kB")

      test(m"SI prefix scales 5_000_000 B to MB"):
        given Prefixes on Bytes[1] = Prefixes(List(Kilo, Mega, Giga, Tera))
        (5_000_000*Byte).show
      . assert(_ == t"5.00 MB")

      test(m"SI prefix scales 1.5×10⁹ B to GB"):
        given prefixes: (Prefixes on Bytes[1]) = Prefixes(List(Kilo, Mega, Giga, Tera))
        (1_500_000_000.0*Byte).show
      . assert(_ == t"1.50 GB")

      test(m"Default floor 1.0 keeps 500 B unscaled"):
        given prefixes: (Prefixes on Bytes[1]) = Prefixes(List(Kilo, Mega, Giga))
        (500*Byte).show
      . assert(_ == t"500 B")

      test(m"Lower floor 0.1 scales 100 B to kB"):
        given prefixes: (Prefixes on Bytes[1]) = Prefixes(List(Kilo, Mega, Giga), 0.1)
        (100*Byte).show
      . assert(_ == t"0.100 kB")

      test(m"Binary prefix scales 5000 B to KiB"):
        given prefixes: (Prefixes on Bytes[1]) = Prefixes(List(Kibi, Mebi, Gibi))
        (5000*Byte).show
      . assert(_ == t"4.88 KiB")

      test(m"Binary prefix scales 5_000_000 B to MiB"):
        given prefixes: (Prefixes on Bytes[1]) = Prefixes(List(Kibi, Mebi, Gibi))
        (5_000_000*Byte).show
      . assert(_ == t"4.77 MiB")

      test(m"Binary prefix scales 4×10⁹ B to GiB"):
        given prefixes: (Prefixes on Bytes[1]) = Prefixes(List(Kibi, Mebi, Gibi))
        (4_000_000_000.0*Byte).show
      . assert(_ == t"3.73 GiB")

      test(m"Negative value uses absolute magnitude for prefix selection"):
        given prefixes: (Prefixes on Bytes[1]) = Prefixes(List(Kilo, Mega, Giga))
        (-5000*Byte).show
      . assert(_ == t"-5.00 kB")

      test(m"Zero uses no prefix"):
        given prefixes: (Prefixes on Bytes[1]) = Prefixes(List(Kilo, Mega))
        (Quantity[Bytes[1]](0.0)).show
      . assert(_ == t"0.00 B")

      test(m"Compound dimension scales as a whole"):
        given prefixes: (Prefixes on Bytes[1] & Seconds[-1]) = Prefixes(List(Kilo, Mega, Giga))
        ((1_500_000_000.0*Byte)/Second).show
      . assert(_ == t"1.50 GB·s¯¹")

      test(m"Value below floor with no smaller prefix falls through to lowest"):
        // 0.5 is below the floor of 1.0 and no sub-1 prefix is configured, so
        // no candidate satisfies the floor; the algorithm falls through to the
        // candidate with the smallest exponent (here `NoPrefix`).
        given prefixes: (Prefixes on Bytes[1]) = Prefixes(List(Mega, Giga), 1.0)
        (0.5*Byte).show
      . assert(_ == t"0.500 B")

    suite(m"Bytecode shape"):
      import classloaders.threadContextClassloader

      def methodBytecode(method: Text)(using Classloader): Optional[Bytecode] =
        safely:
          Classfile[Probes.type].let(_.methods.seek(_.name == method)).let(_.bytecode)

      // True when the bytecode contains a virtual / interface dispatch to a
      // typeclass operation (`negate`, `add`, etc.). Virtual calls to a
      // given accessor (such as `Quantity$.negatable()`) are dead code once
      // the typeclass operation is inlined and don't count.
      def callsTypeclassOp(bytecode: Bytecode): Boolean =
        val ops = Set(t"negate", t"add", t"subtract", t"multiply", t"divide", t"root", t"op")
        bytecode.instructions.exists: instruction =>
          instruction.opcode match
            case Bytecode.Opcode.Invokevirtual(_, name, _)      => ops.has(name)
            case Bytecode.Opcode.Invokeinterface(_, name, _, _) => ops.has(name)
            case _                                              => false

      def hasBoxing(bytecode: Bytecode): Boolean =
        bytecode.instructions.exists: instruction =>
          instruction.opcode match
            case Bytecode.Opcode.Invokestatic(owner, method, _) =>
              (owner.s.contains("Double") || owner.s.contains("BoxesRunTime"))
              && (method.s.contains("box") || method == t"valueOf")
            case _ =>
              false

      def containsDneg(bytecode: Bytecode): Boolean =
        bytecode.instructions.exists: instruction =>
          instruction.opcode match
            case Bytecode.Opcode.Dneg => true
            case _                    => false

      def containsDmul(bytecode: Bytecode): Boolean =
        bytecode.instructions.exists: instruction =>
          instruction.opcode match
            case Bytecode.Opcode.Dmul => true
            case _                    => false

      def containsDdiv(bytecode: Bytecode): Boolean =
        bytecode.instructions.exists: instruction =>
          instruction.opcode match
            case Bytecode.Opcode.Ddiv => true
            case _                    => false

      def containsDadd(bytecode: Bytecode): Boolean =
        bytecode.instructions.exists: instruction =>
          instruction.opcode match
            case Bytecode.Opcode.Dadd => true
            case _                    => false

      def containsDsub(bytecode: Bytecode): Boolean =
        bytecode.instructions.exists: instruction =>
          instruction.opcode match
            case Bytecode.Opcode.Dsub => true
            case _                    => false

      test(m"Quantity negation has no virtual call to `negate`"):
        methodBytecode(t"viaQuantity_negate").lay(true)(callsTypeclassOp)
      . assert(_ == false)

      test(m"Quantity negation has no boxing"):
        methodBytecode(t"viaQuantity_negate").lay(true)(hasBoxing)
      . assert(_ == false)

      test(m"Quantity negation contains the primitive `Dneg` instruction"):
        methodBytecode(t"viaQuantity_negate").lay(false)(containsDneg)
      . assert(_ == true)

      test(m"Quantity * Double contains the primitive `Dmul` instruction"):
        methodBytecode(t"viaQuantity_mulScalar").lay(false)(containsDmul)
      . assert(_ == true)

      test(m"Quantity / Double contains the primitive `Ddiv` instruction"):
        methodBytecode(t"viaQuantity_divScalar").lay(false)(containsDdiv)
      . assert(_ == true)

      test(m"Quantity * Double has no virtual call to `multiply`"):
        methodBytecode(t"viaQuantity_mulScalar").lay(true)(callsTypeclassOp)
      . assert(_ == false)

      test(m"Quantity / Double has no virtual call to `divide`"):
        methodBytecode(t"viaQuantity_divScalar").lay(true)(callsTypeclassOp)
      . assert(_ == false)

      test(m"Quantity + Quantity contains the primitive `Dadd` instruction"):
        methodBytecode(t"viaQuantity_addQ").lay(false)(containsDadd)
      . assert(_ == true)

      test(m"Quantity + Quantity has no virtual call to `add` or `op`"):
        methodBytecode(t"viaQuantity_addQ").lay(true)(callsTypeclassOp)
      . assert(_ == false)

      test(m"Quantity - Quantity contains the primitive `Dsub` instruction"):
        methodBytecode(t"viaQuantity_subQ").lay(false)(containsDsub)
      . assert(_ == true)

      test(m"Quantity - Quantity has no virtual call to `subtract` or `op`"):
        methodBytecode(t"viaQuantity_subQ").lay(true)(callsTypeclassOp)
      . assert(_ == false)

      test(m"Quantity * Quantity contains the primitive `Dmul` instruction"):
        methodBytecode(t"viaQuantity_mulQ").lay(false)(containsDmul)
      . assert(_ == true)

      test(m"Quantity * Quantity has no virtual call to `multiply` or `op`"):
        methodBytecode(t"viaQuantity_mulQ").lay(true)(callsTypeclassOp)
      . assert(_ == false)

      test(m"Quantity / Quantity contains the primitive `Ddiv` instruction"):
        methodBytecode(t"viaQuantity_divQ").lay(false)(containsDdiv)
      . assert(_ == true)

      test(m"Quantity / Quantity has no virtual call to `divide` or `op`"):
        methodBytecode(t"viaQuantity_divQ").lay(true)(callsTypeclassOp)
      . assert(_ == false)


// `Probes` whose bytecode is inspected by the bytecode tests. Kept in the
// same source file as `Tests` because the `demilitarize` macro is sensitive
// to cross-file references in the same package's test source set.
object Probes:
  // The displacement `s = ut + ½at²` for any consistent units: each constraint names the result
  // of the one before it, so the units are resolved at each call (#2466).
  transparent inline def motion
    [ velocity     <: Measure,
      time         <: Measure,
      acceleration <: Measure ]
    ( initial: Quantity[velocity],
      elapsed: Quantity[time],
      rate:    Quantity[acceleration] )
    ( using vt: Quantity[velocity] is Multiplicable by Quantity[time],
            at: Quantity[acceleration] is Multiplicable by Quantity[time] )
    ( using att: at.Result is Multiplicable by Quantity[time] )
    ( using add: vt.Result is Addable by att.Result ) =

    initial*elapsed + 0.5*rate*elapsed*elapsed

  def viaQuantity_negate(x: Quantity[Metres[1]]): Quantity[Metres[1]] = -x
  def viaDouble_negate(x: Double): Double = -x

  def viaQuantity_mulScalar(x: Quantity[Metres[1]], y: Double): Quantity[Metres[1]] = x*y
  def viaDouble_mul(x: Double, y: Double): Double = x*y

  def viaQuantity_divScalar(x: Quantity[Metres[1]], y: Double): Quantity[Metres[1]] = x/y
  def viaDouble_div(x: Double, y: Double): Double = x/y

  def viaQuantity_addQ(x: Quantity[Metres[1]], y: Quantity[Metres[1]]): Quantity[Metres[1]] = x + y
  def viaQuantity_subQ(x: Quantity[Metres[1]], y: Quantity[Metres[1]]): Quantity[Metres[1]] = x - y
  def viaQuantity_mulQ(x: Quantity[Metres[1]], y: Quantity[Metres[1]]): Quantity[Metres[2]] = x*y
  def viaQuantity_divQ(x: Quantity[Metres[2]], y: Quantity[Metres[1]]): Quantity[Metres[1]] = x/y
