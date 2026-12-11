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
package iridescence

import scala.compiletime

import soundness.*
import anticipation.Channel.{Alpha, Blue, Green, Grey, Red}

// Outside the suite, where there is no `Colorimetry` in scope: what the message is about.
object Unlit:
  def messages: List[Text] = demilitarize(Srgb(0.8, 0.2, 0.2).to[Cielab]).map(_.message)

object Tests extends Suite("color", m"Iridescence tests"):
  given Colorimetry = colorimetry.daylightColorimetry

  def run(): Unit =
    // A missing `Inspectable` is never a compile error, so coverage is held in place by
    // asserting on the renderings: `fallbacks` returns those which used a marked fallback.
    suite(m"Native-rendering coverage"):
      test(m"a packed 12-bit colour inspects as hexadecimal"):
        Rgb12(15, 0, 15).inspect
      . assert(_ == t"#f0f")

      test(m"a packed 32-bit colour inspects as its three channels"):
        Rgb32(1023, 4095, 0).inspect
      . assert(_ == t"rgb32(1023, 4095, 0)")

      test(m"iridescence's packed colour types inspect natively"):
        Inspectable.fallbacks(Rgb12(15, 0, 15).inspect, Rgb32(1023, 4095, 0).inspect)
      . assert(_ == Nil)

    suite(m"Roundtrip tests"):

      given Srgb is Checkable against Srgb = (left, right) =>
        left.red === (right.red +/- 0.01)
        && left.green === (right.green +/- 0.01)
        && left.blue === (right.blue +/- 0.01)

      given Hsv is Checkable against Hsv = (left, right) =>
        left.hue.turns === (right.hue.turns +/- 0.05)
        && left.saturation === (right.saturation +/- 0.05)
        && left.value === (right.value +/- 0.05)

      for color <- WebColors.colors.reverse do
        test(m"sRGB to L*a*b*"):
          color.to[Cielab].to[Srgb]
        . assert(_ === color.to[Srgb])

        test(m"HSV to sRGB and back"):
          color.to[Hsv].to[Srgb]
        . assert(_ === color.to[Srgb])

        test(m"sRGB to CMY and back"):
          color.to[Cmy].to[Srgb]
        . assert(_ === color.to[Srgb])

        test(m"sRGB to CMYK and back"):
          color.to[Cmyk].to[Srgb]
        . assert(_ === color.to[Srgb])

        test(m"sRGB to XYZ and back"):
          color.to[Xyz].to[Srgb]
        . assert(_ === color.to[Srgb])

        test(m"sRGB to HSL and back"):
          color.to[Hsl].to[Srgb]
        . assert(_ === color.to[Srgb])

    suite(m"Interpolator tests"):
      test(m"Read a hex value with a leading hash"):
        rgb"#abcdef"
      . assert(_ == Chroma(171, 205, 239))

      test(m"The color of a literal is an Srgb, and inspects as one"):
        rgb"#ff0000".color.inspect
      . assert(_ == Srgb(1.0, 0.0, 0.0).inspect)

      test(m"A red in CIELAB is far along the green-red axis"):
        val tomato = rgb"#ff6347".color.to[Cielab]
        tomato.greenRed > tomato.blueYellow && tomato.greenRed > 50
      . assert(identity(_))

      test(m"A blue in CIELAB is negative along the blue-yellow axis"):
        rgb"#0000ff".color.to[Cielab].blueYellow < -50
      . assert(identity(_))

      test(m"CIELAB's coordinates are L*, a* and b*, in that order"):
        val color = Cielab(50, 10, -20)
        (color.lightness, color.greenRed, color.blueYellow)
      . assert(_ == (50.0, 10.0, -20.0))

      test(m"A color survives the journey to CIELAB and back"):
        val back = Srgb(0.8, 0.2, 0.2).to[Cielab].to[Srgb]
        (back.red - 0.8).abs < 0.01 && (back.green - 0.2).abs < 0.01 && (back.blue - 0.2).abs < 0.01
      . assert(identity(_))

      test(m"A channel which a pixel's layout lacks is refused as that"):
        demilitarize(Pixel[Rgb](Srgb(1.0, 0.0, 0.5)).alpha).map(_.message)
      . assert(_ == List(t"this pixel's layout has no alpha channel"))

      test(m"The channels of a layout are reached from the soundness package"):
        summon[Channel.Storage[(Channel.Red[5], Channel.Green[6], Channel.Blue[5])] =:= Short]
      . assert(_ => true)

      test(m"A conversion to CIELAB with no white point asks for a Colorimetry"):
        Unlit.messages
      . assert(_.exists(_.contains("import a Colorimetry from colorimetry")))

      test(m"A conversion which does not exist is refused as that"):
        demilitarize(Hsl(Angle(0), 0.5, 0.5).to[Cmyk]).map(_.message)
      . assert(_ == List(t"there is no conversion from a Hsl to a Cmyk"))

      test(m"A blend mode which does not apply to CIELAB is refused as that"):
        demilitarize:
          import mixing.multiplyMixing
          1*Cielab(0, 0, 0) + 1*Cielab(40, 20, 10)
        . map(_.message)
      . assert(_.exists(_.contains("the only blend mode for a Cielab is mixing.proportionalMixing")))

      test(m"Mixing with no blend mode in scope asks for one"):
        demilitarize(1*Srgb(1.0, 0.0, 0.0) + 1*Srgb(0.0, 0.0, 1.0)).map(_.message)
      . assert(_.exists(_.contains("import one from mixing")))

      test(m"A color literal inspects as the literal which makes it"):
        rgb"#abcdef".inspect
      . assert(_ == t"""rgb"#abcdef"""")

      test(m"A color with small channels inspects with every digit"):
        rgb"#000a0f".inspect
      . assert(_ == t"""rgb"#000a0f"""")

      test(m"A color in another space is chromatic by its own type"):
        val hsl: Hsl = rgb"#cc3366".color.to[Hsl]
        val general: Color in Hsl = hsl
        summon[Hsl is Chromatic].convert(hsl) == general.chroma
      . assert(identity(_))

      test(m"Read a hex value without a leading hash"):
        rgb"abcdef"
      . assert(_ == Chroma(171, 205, 239))

      test(m"Read black"):
        rgb"#000000"
      . assert(_ == Chroma(0, 0, 0))

      test(m"Read white"):
        rgb"#ffffff"
      . assert(_ == Chroma(255, 255, 255))

      test(m"A hex colour converts directly to a colour in Srgb"):
        rgb"#abcdef".color
      . assert(_ == Srgb(171/255.0, 205/255.0, 239/255.0))

      test(m"A hex colour agrees with the same colour through a pixel"):
        rgb"#abcdef".color == rgb"#abcdef".packed.srgb
      . assert(_ == true)

    suite(m"Chroma channels"):
      test(m"The red channel ignores bits above the low twenty-four"):
        Chroma(0x7fabcdef).red
      . assert(_ == 0xab)

      test(m"An over-wide Chroma still converts to a colour in gamut"):
        Chroma(0x7fabcdef).color
      . assert(_ == Srgb(171/255.0, 205/255.0, 239/255.0))

      test(m"A Chroma is its own Chromatic conversion"):
        summon[Chroma is Chromatic].convert(rgb"#abcdef")
      . assert(_ == rgb"#abcdef")

    suite(m"Hsl manipulation"):
      test(m"saturate stays in Hsl"):
        Hsl(180.deg, 0.3, 0.4).saturate
      . assert(_ == Hsl(180.deg, 1.0, 0.4))

      test(m"desaturate stays in Hsl"):
        Hsl(180.deg, 0.3, 0.4).desaturate
      . assert(_ == Hsl(180.deg, 0.0, 0.4))

      test(m"rotate by a full turn leaves the hue alone"):
        Hsl(180.deg, 0.3, 0.4).rotate(360.deg).hue.degrees
      . assert(_ === 180.0 +/- 1e-9)

      test(m"rotate by 180 degrees produces the complement"):
        Hsl(90.deg, 0.3, 0.4).rotate(180.deg).hue.degrees
      . assert(_ === 270.0 +/- 1e-9)

      test(m"rotate backwards past zero wraps to the top of the circle"):
        Hsl(90.deg, 0.3, 0.4).rotate((-135).deg).hue.degrees
      . assert(_ === 315.0 +/- 1e-9)

      test(m"rotate backwards onto zero does not wrap to a full turn"):
        Hsl(90.deg, 0.3, 0.4).rotate((-90).deg).hue.degrees
      . assert(_ === 0.0 +/- 1e-9)

      test(m"complement matches a 180-degree rotation"):
        Hsl(90.deg, 0.3, 0.4).complement
      . assert(_ == Hsl(90.deg, 0.3, 0.4).rotate(180.deg))

      test(m"pure has maximum saturation at mid lightness"):
        Hsl(108.deg, 0.2, 0.7).pure
      . assert(_ == Hsl(108.deg, 1.0, 0.5))

      test(m"lighten moves halfway toward 1"):
        Hsl(180.deg, 0.3, 0.4).lighten(0.5).lightness
      . assert(_.coincides(0.7))

      test(m"darken moves halfway toward 0"):
        Hsl(180.deg, 0.3, 0.4).darken(0.5).lightness
      . assert(_.coincides(0.2))

    suite(m"Hsv manipulation"):
      test(m"saturate stays in Hsv"):
        Hsv(180.deg, 0.3, 0.4).saturate
      . assert(_ == Hsv(180.deg, 1.0, 0.4))

      test(m"desaturate stays in Hsv"):
        Hsv(180.deg, 0.3, 0.4).desaturate
      . assert(_ == Hsv(180.deg, 0.0, 0.4))

      test(m"rotate by 120 degrees advances a third of a turn"):
        Hsv(90.deg, 0.3, 0.4).rotate(120.deg).hue.degrees
      . assert(_ === 210.0 +/- 1e-9)

      test(m"complement matches a 180-degree rotation"):
        Hsv(90.deg, 0.3, 0.4).complement
      . assert(_ == Hsv(90.deg, 0.3, 0.4).rotate(180.deg))

      test(m"pure has maximum saturation and value"):
        Hsv(108.deg, 0.2, 0.7).pure
      . assert(_ == Hsv(108.deg, 1.0, 1.0))

      test(m"shade(0) is a no-op"):
        Hsv(180.deg, 0.3, 0.4).shade(0)
      . assert(_ == Hsv(180.deg, 0.3, 0.4))

      test(m"shade(1) drives value to 0"):
        Hsv(180.deg, 0.3, 0.4).shade(1).value
      . assert(_.coincides(0.0))

      test(m"tint(0) is a no-op"):
        Hsv(180.deg, 0.3, 0.4).tint(0)
      . assert(_ == Hsv(180.deg, 0.3, 0.4))

      test(m"tint(1) drives saturation to 0"):
        Hsv(180.deg, 0.3, 0.4).tint(1).saturation
      . assert(_.coincides(0.0))

    suite(m"Srgb manipulation"):
      test(m"mix at 0 returns the receiver"):
        Srgb(0.2, 0.4, 0.6).mix(Srgb(0.8, 0.6, 0.4), 0)
      . assert(_ == Srgb(0.2, 0.4, 0.6))

      test(m"mix at 1 returns the argument"):
        Srgb(0.2, 0.4, 0.6).mix(Srgb(0.8, 0.6, 0.4), 1)
      . assert(_ == Srgb(0.8, 0.6, 0.4))

      test(m"mix at 0.5 averages the channels"):
        Srgb(0.2, 0.4, 0.6).mix(Srgb(0.8, 0.6, 0.4))
      . assert(_ == Srgb(0.5, 0.5, 0.5))

    suite(m"Proportional mixing"):
      import mixing.proportionalMixing

      given Srgb is Checkable against Srgb = (left, right) =>
        left.red === (right.red +/- 1e-9)
        && left.green === (right.green +/- 1e-9)
        && left.blue === (right.blue +/- 1e-9)

      test(m"one part of a color is that color"):
        (1*Srgb(0.2, 0.4, 0.6)).to[Srgb]
      . assert(_ == Srgb(0.2, 0.4, 0.6))

      test(m"five parts of a color is still that color"):
        (5*Srgb(0.2, 0.4, 0.6)).to[Srgb]
      . assert(_ == Srgb(0.2, 0.4, 0.6))

      test(m"equal parts average the channels"):
        (1*Srgb(0.2, 0.4, 0.6) + 1*Srgb(0.8, 0.6, 0.4)).to[Srgb]
      . assert(_ === Srgb(0.5, 0.5, 0.5))

      test(m"unequal parts weight the mix"):
        (3*Srgb(0.0, 0.0, 0.0) + 1*Srgb(1.0, 1.0, 1.0)).to[Srgb]
      . assert(_ === Srgb(0.25, 0.25, 0.25))

      test(m"parts are proportions, not absolutes"):
        (30*Srgb(0.0, 0.0, 0.0) + 10*Srgb(1.0, 1.0, 1.0)).to[Srgb]
      . assert(_ === Srgb(0.25, 0.25, 0.25))

      test(m"a third daub is weighted against the running total"):
        (1*Srgb(1.0, 0, 0) + 1*Srgb(0, 1.0, 0) + 1*Srgb(0, 0, 1.0)).to[Srgb]
      . assert(_ === Srgb(1.0/3, 1.0/3, 1.0/3))

      test(m"proportional mixing is commutative"):
        (5*Srgb(0.2, 0.4, 0.6) + 3*Srgb(0.8, 0.6, 0.4)).to[Srgb]
      . assert(_ === (3*Srgb(0.8, 0.6, 0.4) + 5*Srgb(0.2, 0.4, 0.6)).to[Srgb])

      test(m"fractional parts mix"):
        (0.5*Srgb(0.0, 0.0, 0.0) + 0.5*Srgb(1.0, 1.0, 1.0)).to[Srgb]
      . assert(_ === Srgb(0.5, 0.5, 0.5))

      test(m"a daub converts to another space"):
        (1*Srgb(0.0, 0.0, 0.0) + 1*Srgb(1.0, 1.0, 1.0)).to[Cmy]
      . assert(_ == Cmy(0.5, 0.5, 0.5))

      test(m"CIELAB mixes on its own coordinates"):
        (1*Cielab(0, 0, 0) + 1*Cielab(40, 20, 10)).to[Cielab]
      . assert(_ == Cielab(20, 10, 5))

      // `WebColors` entries are typed `Color in Srgb` rather than `Srgb`, so these also pin the
      // inference that normalizes both spellings to the same `Daub[Srgb]`.
      test(m"five parts red and three parts yellow make an orange"):
        (5*WebColors.Red + 3*WebColors.Yellow).to[Srgb]
      . assert(_ === Srgb(1, 0.375, 0))

      test(m"a mixture of named colors converts to another space"):
        (5*WebColors.Red + 3*WebColors.Yellow).to[Hsl].hue.degrees
      . assert(_ === 22.5 +/- 1e-9)

      test(m"a named color and a literal color mix together"):
        (5*WebColors.Red + 3*Srgb(1, 1, 0)).to[Srgb]
      . assert(_ === Srgb(1, 0.375, 0))

    suite(m"Mixing modes"):
      given Srgb is Checkable against Srgb = (left, right) =>
        left.red === (right.red +/- 1e-9)
        && left.green === (right.green +/- 1e-9)
        && left.blue === (right.blue +/- 1e-9)

      test(m"multiply darkens toward the product of the channels"):
        import mixing.multiplyMixing
        (1*Srgb(1.0, 0.5, 0.5) + 1*Srgb(0.5, 0.5, 1.0)).to[Srgb]
      . assert(_ === Srgb(0.75, 0.375, 0.5))

      test(m"screen lightens toward white"):
        import mixing.screenMixing
        (1*Srgb(0.5, 0.5, 0.5) + 1*Srgb(0.5, 0.5, 0.5)).to[Srgb]
      . assert(_ === Srgb(0.625, 0.625, 0.625))

      test(m"darken pulls each channel toward the lower of the two"):
        import mixing.darkenMixing
        (1*Srgb(0.2, 0.8, 0.5) + 1*Srgb(0.6, 0.4, 0.5)).to[Srgb]
      . assert(_ === Srgb(0.2, 0.6, 0.5))

      test(m"lighten pulls each channel toward the higher of the two"):
        import mixing.lightenMixing
        (1*Srgb(0.2, 0.8, 0.5) + 1*Srgb(0.6, 0.4, 0.5)).to[Srgb]
      . assert(_ === Srgb(0.4, 0.8, 0.5))

      test(m"difference pulls each channel toward the gap between them"):
        import mixing.differenceMixing
        (1*Srgb(0.2, 0.8, 0.5) + 1*Srgb(0.6, 0.4, 0.5)).to[Srgb]
      . assert(_ === Srgb(0.3, 0.6, 0.25))

      test(m"a mode acts in proportion to the added daub's share"):
        import mixing.multiplyMixing
        (3*Srgb(1.0, 1.0, 1.0) + 1*Srgb(0.0, 0.0, 0.0)).to[Srgb]
      . assert(_ === Srgb(0.75, 0.75, 0.75))

      test(m"a smaller share of the same daub moves the backdrop less"):
        import mixing.multiplyMixing
        (9*Srgb(1.0, 1.0, 1.0) + 1*Srgb(0.0, 0.0, 0.0)).to[Srgb]
      . assert(_ === Srgb(0.9, 0.9, 0.9))

      test(m"a mode other than proportional is not commutative"):
        import mixing.differenceMixing
        (3*Srgb(0.8, 0.8, 0.8) + 1*Srgb(0.2, 0.2, 0.2)).to[Srgb]
      . assert(_ === Srgb(0.75, 0.75, 0.75))

      test(m"the same two daubs in the other order give a different color"):
        import mixing.differenceMixing
        (1*Srgb(0.2, 0.2, 0.2) + 3*Srgb(0.8, 0.8, 0.8)).to[Srgb]
      . assert(_ === Srgb(0.5, 0.5, 0.5))

      test(m"yellow and cyan multiply to a green, as paint mixes"):
        import mixing.multiplyMixing
        (1*WebColors.Yellow + 1*WebColors.Cyan).to[Srgb]
      . assert(_ === Srgb(0.5, 1, 0))

      test(m"a daub of no parts takes no part in the mix"):
        import mixing.multiplyMixing
        (0*Srgb(1.0, 0.0, 0.0) + 1*Srgb(0.0, 0.0, 1.0)).to[Srgb]
      . assert(_ === Srgb(0.0, 0.0, 1.0))

      test(m"a channel mode is rejected in a space with unbounded coordinates"):
        demilitarize:
          import mixing.multiplyMixing
          1*Cielab(0, 0, 0) + 1*Cielab(40, 20, 10)
        . map(_.message)
      . assert(!_.nil)

    suite(m"Cielab manipulation"):
      test(m"delta to self is zero"):
        Cielab(50, 10, -20).delta(Cielab(50, 10, -20))
      . assert(_.coincides(0.0))

      test(m"delta is a 3-D Euclidean distance"):
        Cielab(0, 0, 0).delta(Cielab(3, 4, 12))
      . assert(_.coincides(13.0))

      test(m"mix at 0.5 averages all axes"):
        Cielab(0, 0, 0).mix(Cielab(40, 20, 10))
      . assert(_ == Cielab(20, 10, 5))

    suite(m"Pixel layouts"):
      test(m"a 24-bit RGB layout is stored in an Int"):
        compiletime.constValue[anticipation.Channel.TotalBits[Rgb]]
      . assert(_ == 24)

      test(m"channels of an 8-bit greyscale layout fit a Byte"):
        summon[anticipation.Channel.Storage[Tuple1[Grey[8]]] =:= Byte]
      . assert(_ != null)

      test(m"a 16-bit RGB layout fits a Short"):
        summon[anticipation.Channel.Storage[(Red[5], Green[6], Blue[5])] =:= Short]
      . assert(_ != null)

      test(m"a 32-bit RGBA layout fits an Int"):
        summon[anticipation.Channel.Storage[Rgba] =:= Int]
      . assert(_ != null)

      test(m"a 64-bit RGBA layout needs a Long"):
        summon[anticipation.Channel.Storage[(Red[16], Green[16], Blue[16], Alpha[16])] =:= Long]
      . assert(_ != null)

      test(m"channel accessors unpack a 10/12/10 pixel"):
        val pixel = Pixel.make[(Red[10], Green[12], Blue[10])](1023L << 22 | 2048L << 10 | 512L)
        (pixel.red, pixel.green, pixel.blue)
      . assert(_ == (1023, 2048, 512))

      test(m"a Chroma converts to an Rgb pixel"):
        val pixel = rgb"#abcdef".packed
        (pixel.red, pixel.green, pixel.blue)
      . assert(_ == (0xab, 0xcd, 0xef))

      test(m"an Rgb pixel converts back to the same Chroma"):
        rgb"#abcdef".packed.chroma
      . assert(_ == rgb"#abcdef")

      test(m"a 10/12/10 pixel rounds to Chroma exactly as Rgb32"):
        Rgb32(600, 3000, 200).packed.chroma
      . assert(_ == Chroma((600*255 + 511)/1023, (3000*255 + 2047)/4095, (200*255 + 511)/1023))

      test(m"an Rgb32 round-trips through Pixel"):
        Rgb32(600, 3000, 200).packed.rgb32
      . assert(_ == Rgb32(600, 3000, 200))

      test(m"a colour packs into an RGBA pixel with full alpha"):
        val pixel = Pixel[Rgba](Srgb(1.0, 0.0, 0.5))
        (pixel.red, pixel.green, pixel.blue, pixel.alpha)
      . assert(_ == (255, 0, 128, 255))

      test(m"a pure colour packs into a CMYK pixel"):
        val pixel = Pixel[Cmyk8](Srgb(1.0, 0.0, 0.0))
        (pixel.cyan, pixel.magenta, pixel.yellow, pixel.key)
      . assert(_ == (0, 255, 255, 0))

      test(m"black packs into a CMYK pixel as pure key"):
        val pixel = Pixel[Cmyk8](Srgb(0.0, 0.0, 0.0))
        (pixel.cyan, pixel.magenta, pixel.yellow, pixel.key)
      . assert(_ == (0, 0, 0, 255))

      test(m"a CMYK pixel converts to Srgb through its colour model"):
        Pixel[Cmyk8](Srgb(1.0, 0.0, 0.0)).chroma
      . assert(_ == Chroma(255, 0, 0))

      test(m"a greyscale pixel scales by Rec. 601 luma"):
        Pixel[Tuple1[Grey[8]]](Srgb(1.0, 1.0, 1.0)).grey
      . assert(_ == 255)

      test(m"a 16-bit channel is exact in proportion"):
        Pixel.make[(Red[16], Green[16], Blue[16])](65535L << 32).proportion["red"]
      . assert(_.coincides(1.0))
