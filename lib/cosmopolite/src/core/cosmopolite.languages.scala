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
package cosmopolite

import anticipation.*
import gossamer.*

// Written by `etc/generate-languages.py` from the IANA Language Subtag Registry of
// 2026-11-30: the 184 languages which have a two-letter code. Do not edit it by hand.
//
// Each language is a value, and a type of the same name which stands for it in the type of
// a `Polyglot` or a `Locale`. Many of the codes are also words used elsewhere (`is`, `as`,
// `to`, `or`), so a language is imported by name: `import languages.{en, fr}`.
object languages:
  // A language's sort order is the root collation's, unless it is given its own. (The types
  // are written without `is`, which is Icelandic here.)
  given collatable: [language] => (Collatable { type Self = language }) = Collatable.root[language]
  given esCollatable: (Collatable { type Self = es }) = Collatable(Collatable.spanish)
  given plCollatable: (Collatable { type Self = pl }) = Collatable(Collatable.polish)

  // The language which a type stands for, sorting text as that type's `Collatable` has it.
  private final class Coded[code](code: Text, name: Text)
    ( using collatable: Collatable { type Self = code } )
  extends Language(code, name):
    type Code = code
    def collation: Collation = collatable.collation

  type aa
  val aa: Language { type Code = aa } = Coded[aa]("aa", "Afar")

  type ab
  val ab: Language { type Code = ab } = Coded[ab]("ab", "Abkhazian")

  type ae
  val ae: Language { type Code = ae } = Coded[ae]("ae", "Avestan")

  type af
  val af: Language { type Code = af } = Coded[af]("af", "Afrikaans")

  type ak
  val ak: Language { type Code = ak } = Coded[ak]("ak", "Akan")

  type am
  val am: Language { type Code = am } = Coded[am]("am", "Amharic")

  type an
  val an: Language { type Code = an } = Coded[an]("an", "Aragonese")

  type ar
  val ar: Language { type Code = ar } = Coded[ar]("ar", "Arabic")

  type as
  val as: Language { type Code = as } = Coded[as]("as", "Assamese")

  type av
  val av: Language { type Code = av } = Coded[av]("av", "Avaric")

  type ay
  val ay: Language { type Code = ay } = Coded[ay]("ay", "Aymara")

  type az
  val az: Language { type Code = az } = Coded[az]("az", "Azerbaijani")

  type ba
  val ba: Language { type Code = ba } = Coded[ba]("ba", "Bashkir")

  type be
  val be: Language { type Code = be } = Coded[be]("be", "Belarusian")

  type bg
  val bg: Language { type Code = bg } = Coded[bg]("bg", "Bulgarian")

  type bi
  val bi: Language { type Code = bi } = Coded[bi]("bi", "Bislama")

  type bm
  val bm: Language { type Code = bm } = Coded[bm]("bm", "Bambara")

  type bn
  val bn: Language { type Code = bn } = Coded[bn]("bn", "Bengali")

  type bo
  val bo: Language { type Code = bo } = Coded[bo]("bo", "Tibetan")

  type br
  val br: Language { type Code = br } = Coded[br]("br", "Breton")

  type bs
  val bs: Language { type Code = bs } = Coded[bs]("bs", "Bosnian")

  type ca
  val ca: Language { type Code = ca } = Coded[ca]("ca", "Catalan")

  type ce
  val ce: Language { type Code = ce } = Coded[ce]("ce", "Chechen")

  type ch
  val ch: Language { type Code = ch } = Coded[ch]("ch", "Chamorro")

  type co
  val co: Language { type Code = co } = Coded[co]("co", "Corsican")

  type cr
  val cr: Language { type Code = cr } = Coded[cr]("cr", "Cree")

  type cs
  val cs: Language { type Code = cs } = Coded[cs]("cs", "Czech")

  type cu
  val cu: Language { type Code = cu } = Coded[cu]("cu", "Church Slavic")

  type cv
  val cv: Language { type Code = cv } = Coded[cv]("cv", "Chuvash")

  type cy
  val cy: Language { type Code = cy } = Coded[cy]("cy", "Welsh")

  type da
  val da: Language { type Code = da } = Coded[da]("da", "Danish")

  type de
  val de: Language { type Code = de } = Coded[de]("de", "German")

  type dv
  val dv: Language { type Code = dv } = Coded[dv]("dv", "Dhivehi")

  type dz
  val dz: Language { type Code = dz } = Coded[dz]("dz", "Dzongkha")

  type ee
  val ee: Language { type Code = ee } = Coded[ee]("ee", "Ewe")

  type el
  val el: Language { type Code = el } = Coded[el]("el", "Modern Greek (1453-)")

  type en
  val en: Language { type Code = en } = Coded[en]("en", "English")

  type eo
  val eo: Language { type Code = eo } = Coded[eo]("eo", "Esperanto")

  type es
  val es: Language { type Code = es } = Coded[es]("es", "Spanish")

  type et
  val et: Language { type Code = et } = Coded[et]("et", "Estonian")

  type eu
  val eu: Language { type Code = eu } = Coded[eu]("eu", "Basque")

  type fa
  val fa: Language { type Code = fa } = Coded[fa]("fa", "Persian")

  type ff
  val ff: Language { type Code = ff } = Coded[ff]("ff", "Fulah")

  type fi
  val fi: Language { type Code = fi } = Coded[fi]("fi", "Finnish")

  type fj
  val fj: Language { type Code = fj } = Coded[fj]("fj", "Fijian")

  type fo
  val fo: Language { type Code = fo } = Coded[fo]("fo", "Faroese")

  type fr
  val fr: Language { type Code = fr } = Coded[fr]("fr", "French")

  type fy
  val fy: Language { type Code = fy } = Coded[fy]("fy", "Western Frisian")

  type ga
  val ga: Language { type Code = ga } = Coded[ga]("ga", "Irish")

  type gd
  val gd: Language { type Code = gd } = Coded[gd]("gd", "Scottish Gaelic")

  type gl
  val gl: Language { type Code = gl } = Coded[gl]("gl", "Galician")

  type gn
  val gn: Language { type Code = gn } = Coded[gn]("gn", "Guarani")

  type gu
  val gu: Language { type Code = gu } = Coded[gu]("gu", "Gujarati")

  type gv
  val gv: Language { type Code = gv } = Coded[gv]("gv", "Manx")

  type ha
  val ha: Language { type Code = ha } = Coded[ha]("ha", "Hausa")

  type he
  val he: Language { type Code = he } = Coded[he]("he", "Hebrew")

  type hi
  val hi: Language { type Code = hi } = Coded[hi]("hi", "Hindi")

  type ho
  val ho: Language { type Code = ho } = Coded[ho]("ho", "Hiri Motu")

  type hr
  val hr: Language { type Code = hr } = Coded[hr]("hr", "Croatian")

  type ht
  val ht: Language { type Code = ht } = Coded[ht]("ht", "Haitian")

  type hu
  val hu: Language { type Code = hu } = Coded[hu]("hu", "Hungarian")

  type hy
  val hy: Language { type Code = hy } = Coded[hy]("hy", "Armenian")

  type hz
  val hz: Language { type Code = hz } = Coded[hz]("hz", "Herero")

  type ia
  val ia: Language { type Code = ia } = Coded[ia]("ia", "Interlingua (IALA)")

  type id
  val id: Language { type Code = id } = Coded[id]("id", "Indonesian")

  type ie
  val ie: Language { type Code = ie } = Coded[ie]("ie", "Interlingue")

  type ig
  val ig: Language { type Code = ig } = Coded[ig]("ig", "Igbo")

  type ii
  val ii: Language { type Code = ii } = Coded[ii]("ii", "Sichuan Yi")

  type ik
  val ik: Language { type Code = ik } = Coded[ik]("ik", "Inupiaq")

  type io
  val io: Language { type Code = io } = Coded[io]("io", "Ido")

  type is
  val is: Language { type Code = is } = Coded[is]("is", "Icelandic")

  type it
  val it: Language { type Code = it } = Coded[it]("it", "Italian")

  type iu
  val iu: Language { type Code = iu } = Coded[iu]("iu", "Canadian Inuktut")

  type ja
  val ja: Language { type Code = ja } = Coded[ja]("ja", "Japanese")

  type jv
  val jv: Language { type Code = jv } = Coded[jv]("jv", "Javanese")

  type ka
  val ka: Language { type Code = ka } = Coded[ka]("ka", "Georgian")

  type kg
  val kg: Language { type Code = kg } = Coded[kg]("kg", "Kongo")

  type ki
  val ki: Language { type Code = ki } = Coded[ki]("ki", "Kikuyu")

  type kj
  val kj: Language { type Code = kj } = Coded[kj]("kj", "Kuanyama")

  type kk
  val kk: Language { type Code = kk } = Coded[kk]("kk", "Kazakh")

  type kl
  val kl: Language { type Code = kl } = Coded[kl]("kl", "Kalaallisut")

  type km
  val km: Language { type Code = km } = Coded[km]("km", "Khmer")

  type kn
  val kn: Language { type Code = kn } = Coded[kn]("kn", "Kannada")

  type ko
  val ko: Language { type Code = ko } = Coded[ko]("ko", "Korean")

  type kr
  val kr: Language { type Code = kr } = Coded[kr]("kr", "Kanuri")

  type ks
  val ks: Language { type Code = ks } = Coded[ks]("ks", "Kashmiri")

  type ku
  val ku: Language { type Code = ku } = Coded[ku]("ku", "Kurdish")

  type kv
  val kv: Language { type Code = kv } = Coded[kv]("kv", "Komi")

  type kw
  val kw: Language { type Code = kw } = Coded[kw]("kw", "Cornish")

  type ky
  val ky: Language { type Code = ky } = Coded[ky]("ky", "Kirghiz")

  type la
  val la: Language { type Code = la } = Coded[la]("la", "Latin")

  type lb
  val lb: Language { type Code = lb } = Coded[lb]("lb", "Luxembourgish")

  type lg
  val lg: Language { type Code = lg } = Coded[lg]("lg", "Ganda")

  type li
  val li: Language { type Code = li } = Coded[li]("li", "Limburgan")

  type ln
  val ln: Language { type Code = ln } = Coded[ln]("ln", "Lingala")

  type lo
  val lo: Language { type Code = lo } = Coded[lo]("lo", "Lao")

  type lt
  val lt: Language { type Code = lt } = Coded[lt]("lt", "Lithuanian")

  type lu
  val lu: Language { type Code = lu } = Coded[lu]("lu", "Luba-Katanga")

  type lv
  val lv: Language { type Code = lv } = Coded[lv]("lv", "Latvian")

  type mg
  val mg: Language { type Code = mg } = Coded[mg]("mg", "Malagasy")

  type mh
  val mh: Language { type Code = mh } = Coded[mh]("mh", "Marshallese")

  type mi
  val mi: Language { type Code = mi } = Coded[mi]("mi", "Maori")

  type mk
  val mk: Language { type Code = mk } = Coded[mk]("mk", "Macedonian")

  type ml
  val ml: Language { type Code = ml } = Coded[ml]("ml", "Malayalam")

  type mn
  val mn: Language { type Code = mn } = Coded[mn]("mn", "Mongolian")

  type mr
  val mr: Language { type Code = mr } = Coded[mr]("mr", "Marathi")

  type ms
  val ms: Language { type Code = ms } = Coded[ms]("ms", "Malay (macrolanguage)")

  type mt
  val mt: Language { type Code = mt } = Coded[mt]("mt", "Maltese")

  type my
  val my: Language { type Code = my } = Coded[my]("my", "Burmese")

  type na
  val na: Language { type Code = na } = Coded[na]("na", "Nauru")

  type nb
  val nb: Language { type Code = nb } = Coded[nb]("nb", "Norwegian Bokmål")

  type nd
  val nd: Language { type Code = nd } = Coded[nd]("nd", "North Ndebele")

  type ne
  val ne: Language { type Code = ne } = Coded[ne]("ne", "Nepali (macrolanguage)")

  type ng
  val ng: Language { type Code = ng } = Coded[ng]("ng", "Ndonga")

  type nl
  val nl: Language { type Code = nl } = Coded[nl]("nl", "Dutch")

  type nn
  val nn: Language { type Code = nn } = Coded[nn]("nn", "Norwegian Nynorsk")

  type no
  val no: Language { type Code = no } = Coded[no]("no", "Norwegian")

  type nr
  val nr: Language { type Code = nr } = Coded[nr]("nr", "South Ndebele")

  type nv
  val nv: Language { type Code = nv } = Coded[nv]("nv", "Navajo")

  type ny
  val ny: Language { type Code = ny } = Coded[ny]("ny", "Chichewa")

  type oc
  val oc: Language { type Code = oc } = Coded[oc]("oc", "Occitan (post 1500)")

  type oj
  val oj: Language { type Code = oj } = Coded[oj]("oj", "Ojibwa")

  type om
  val om: Language { type Code = om } = Coded[om]("om", "Oromo")

  type or
  val or: Language { type Code = or } = Coded[or]("or", "Oriya (macrolanguage)")

  type os
  val os: Language { type Code = os } = Coded[os]("os", "Iron Ossetic")

  type pa
  val pa: Language { type Code = pa } = Coded[pa]("pa", "Panjabi")

  type pi
  val pi: Language { type Code = pi } = Coded[pi]("pi", "Pali")

  type pl
  val pl: Language { type Code = pl } = Coded[pl]("pl", "Polish")

  type ps
  val ps: Language { type Code = ps } = Coded[ps]("ps", "Pushto")

  type pt
  val pt: Language { type Code = pt } = Coded[pt]("pt", "Portuguese")

  type qu
  val qu: Language { type Code = qu } = Coded[qu]("qu", "Quechua")

  type rm
  val rm: Language { type Code = rm } = Coded[rm]("rm", "Romansh")

  type rn
  val rn: Language { type Code = rn } = Coded[rn]("rn", "Rundi")

  type ro
  val ro: Language { type Code = ro } = Coded[ro]("ro", "Romanian")

  type ru
  val ru: Language { type Code = ru } = Coded[ru]("ru", "Russian")

  type rw
  val rw: Language { type Code = rw } = Coded[rw]("rw", "Kinyarwanda")

  type sa
  val sa: Language { type Code = sa } = Coded[sa]("sa", "Sanskrit")

  type sc
  val sc: Language { type Code = sc } = Coded[sc]("sc", "Sardinian")

  type sd
  val sd: Language { type Code = sd } = Coded[sd]("sd", "Sindhi")

  type se
  val se: Language { type Code = se } = Coded[se]("se", "Northern Sami")

  type sg
  val sg: Language { type Code = sg } = Coded[sg]("sg", "Sango")

  type sh
  val sh: Language { type Code = sh } = Coded[sh]("sh", "Serbo-Croatian")

  type si
  val si: Language { type Code = si } = Coded[si]("si", "Sinhala")

  type sk
  val sk: Language { type Code = sk } = Coded[sk]("sk", "Slovak")

  type sl
  val sl: Language { type Code = sl } = Coded[sl]("sl", "Slovenian")

  type sm
  val sm: Language { type Code = sm } = Coded[sm]("sm", "Samoan")

  type sn
  val sn: Language { type Code = sn } = Coded[sn]("sn", "Shona")

  type so
  val so: Language { type Code = so } = Coded[so]("so", "Somali")

  type sq
  val sq: Language { type Code = sq } = Coded[sq]("sq", "Albanian")

  type sr
  val sr: Language { type Code = sr } = Coded[sr]("sr", "Serbian")

  type ss
  val ss: Language { type Code = ss } = Coded[ss]("ss", "Swati")

  type st
  val st: Language { type Code = st } = Coded[st]("st", "Southern Sotho")

  type su
  val su: Language { type Code = su } = Coded[su]("su", "Sundanese")

  type sv
  val sv: Language { type Code = sv } = Coded[sv]("sv", "Swedish")

  type sw
  val sw: Language { type Code = sw } = Coded[sw]("sw", "Swahili (macrolanguage)")

  type ta
  val ta: Language { type Code = ta } = Coded[ta]("ta", "Tamil")

  type te
  val te: Language { type Code = te } = Coded[te]("te", "Telugu")

  type tg
  val tg: Language { type Code = tg } = Coded[tg]("tg", "Tajik")

  type th
  val th: Language { type Code = th } = Coded[th]("th", "Thai")

  type ti
  val ti: Language { type Code = ti } = Coded[ti]("ti", "Tigrinya")

  type tk
  val tk: Language { type Code = tk } = Coded[tk]("tk", "Turkmen")

  type tl
  val tl: Language { type Code = tl } = Coded[tl]("tl", "Tagalog")

  type tn
  val tn: Language { type Code = tn } = Coded[tn]("tn", "Tswana")

  type to
  val to: Language { type Code = to } = Coded[to]("to", "Tonga (Tonga Islands)")

  type tr
  val tr: Language { type Code = tr } = Coded[tr]("tr", "Turkish")

  type ts
  val ts: Language { type Code = ts } = Coded[ts]("ts", "Tsonga")

  type tt
  val tt: Language { type Code = tt } = Coded[tt]("tt", "Tatar")

  type tw
  val tw: Language { type Code = tw } = Coded[tw]("tw", "Twi")

  type ty
  val ty: Language { type Code = ty } = Coded[ty]("ty", "Tahitian")

  type ug
  val ug: Language { type Code = ug } = Coded[ug]("ug", "Uighur")

  type uk
  val uk: Language { type Code = uk } = Coded[uk]("uk", "Ukrainian")

  type ur
  val ur: Language { type Code = ur } = Coded[ur]("ur", "Urdu")

  type uz
  val uz: Language { type Code = uz } = Coded[uz]("uz", "Uzbek")

  type ve
  val ve: Language { type Code = ve } = Coded[ve]("ve", "Venda")

  type vi
  val vi: Language { type Code = vi } = Coded[vi]("vi", "Vietnamese")

  type vo
  val vo: Language { type Code = vo } = Coded[vo]("vo", "Volapük")

  type wa
  val wa: Language { type Code = wa } = Coded[wa]("wa", "Walloon")

  type wo
  val wo: Language { type Code = wo } = Coded[wo]("wo", "Wolof")

  type xh
  val xh: Language { type Code = xh } = Coded[xh]("xh", "Xhosa")

  type yi
  val yi: Language { type Code = yi } = Coded[yi]("yi", "Yiddish")

  type yo
  val yo: Language { type Code = yo } = Coded[yo]("yo", "Yoruba")

  type za
  val za: Language { type Code = za } = Coded[za]("za", "Zhuang")

  type zh
  val zh: Language { type Code = zh } = Coded[zh]("zh", "Chinese")

  type zu
  val zu: Language { type Code = zu } = Coded[zu]("zu", "Zulu")
