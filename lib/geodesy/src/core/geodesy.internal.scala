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
package geodesy

import scala.math

import anticipation.*
import gossamer.*
import hypotenuse.*
import prepositional.*
import spectacular.*

object internal:
  private given decimalizer: Decimalizer = Decimalizer(decimalPlaces = 6)

  opaque type Location = Long

  object Location:
    // A location is its packed latitude and longitude, so it is compared as that `Long`.
    given discernible: Location is Discernible = summon[Long is Discernible]

    given encodable: Location is Encodable in Text = location =>
      t"${location.latitude.degrees},${location.longitude.degrees}"

    // The encoded form rounds to six decimal places (the file's `Decimalizer`) and is a bare pair
    // of numbers; inspection reuses `Angle`'s own full-precision rendering for each component, and
    // the crosshair marks the pair as a position on the globe rather than two loose angles.
    given inspectable: [location <: Location] => location is Inspectable = location =>
      t"⌖${(location: Location).latitude.inspect},${(location: Location).longitude.inspect}"

    private def fromAngle(latitude: Angle, longitude: Angle): Location =
      (encodeLatitude(latitude).toLong << 32) | (encodeLongitude(longitude) & 0xffffffffL)

    private def encodeLatitude(latitude: Angle): Int =
      (latitude.radians*2*Int.MaxValue/math.Pi).toInt

    // Longitude is stored in its canonical range, [-π, π), so that a western longitude keeps its
    // sign; offsetting it by π instead pushed every negative longitude past `Int.MinValue`, where
    // `toInt` saturates, and they all came back as zero.
    private def encodeLongitude(longitude: Angle): Int =
      (longitude.canonical.radians*Int.MaxValue/math.Pi).toInt

    def apply(latitude: Angle, longitude: Angle): Location = fromAngle(latitude, longitude)

    // Millionths of a degree, as fixed-point coordinates are often stored. It is named, and
    // not an overload of `apply`, so that `Location(51, 0)` cannot be read as 51° N.
    def microdegrees(north: Int, east: Int): Location =
      fromAngle(Angle.degrees(north/1000000.0), Angle.degrees(east/1000000.0))

  extension (left: Location)
    def latitude: Angle = Angle(((left >>> 32) & 0xffffffffL).toInt.toDouble/2/Int.MaxValue*π)

    def longitude: Angle = Angle((left & 0xffffffffL).toInt.toDouble/Int.MaxValue*π)
    def pair: (Angle, Angle) = (latitude, longitude)

    def geohash(length: Int): Text =

      val bits = length*5
      val lat: Int = ((left >>> 32)&0xffffffffL).toInt

      val long: Int = (left&0xffffffffL).toInt

      def recur(value: Long, latMin: Long, latMax: Long, longMin: Long, longMax: Long, count: Int)
      :   Long =

        if count >= bits then value else (count%2).absolve match
          case 0 =>
            val midpoint = (longMin + longMax)/2

            if long < midpoint
            then recur(value << 1, latMin, latMax, longMin, midpoint, count + 1)
            else recur((value << 1) | 1L, latMin, latMax, midpoint, longMax, count + 1)

          case 1 =>
            val midpoint = (latMin + latMax)/2

            if lat < midpoint
            then recur(value << 1, latMin, midpoint, longMin, longMax, count + 1)
            else recur((value << 1) | 1L, midpoint, latMax, longMin, longMax, count + 1)


      val binary = recur(0L, Int.MinValue + 1, Int.MaxValue, Int.MinValue + 1, Int.MaxValue, 0)

      Text:
        Array.tabulate[Char](length): index =>
          Primitive.charAt
            ( "0123456789bcdefghjkmnpqrstuvwxyz", (binary >> ((length - index - 1)*5)&31).toInt )

    def surfaceDistance(right: Location): Angle =
      val lat0 = left.latitude.radians
      val lat1 = right.latitude.radians
      val dLat = math.abs(lat0 - lat1)
      val dLng = math.abs(left.longitude.radians - right.longitude.radians)

      val a =
        math.pow(math.sin(dLat/2), 2) + math.cos(lat0)*math.cos(lat1)*math.pow(math.sin(dLng/2), 2)

      Angle(2*math.atan2(math.sqrt(a), math.sqrt(1 - a)))

    def bearing[compass: Directional](right: Location): compass =
      val lat0 = left.latitude.radians
      val lat1 = right.latitude.radians
      val dLng = right.longitude.radians - left.longitude.radians

      val result: Double =
        math.atan2
          ( math.sin(dLng)*math.cos(lat1),
            math.cos(lat0)*math.sin(lat1) - math.sin(lat0)*math.cos(lat1)*math.cos(dLng) )

      compass.direction(Angle(result).principal)
