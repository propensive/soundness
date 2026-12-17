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
  val aa: Language { type Code = aa } = Coded[aa](t"aa", t"Afar")

  type ab
  val ab: Language { type Code = ab } = Coded[ab](t"ab", t"Abkhazian")

  type ae
  val ae: Language { type Code = ae } = Coded[ae](t"ae", t"Avestan")

  type af
  val af: Language { type Code = af } = Coded[af](t"af", t"Afrikaans")

  type ak
  val ak: Language { type Code = ak } = Coded[ak](t"ak", t"Akan")

  type am
  val am: Language { type Code = am } = Coded[am](t"am", t"Amharic")

  type an
  val an: Language { type Code = an } = Coded[an](t"an", t"Aragonese")

  type ar
  val ar: Language { type Code = ar } = Coded[ar](t"ar", t"Arabic")

  type as
  val as: Language { type Code = as } = Coded[as](t"as", t"Assamese")

  type av
  val av: Language { type Code = av } = Coded[av](t"av", t"Avaric")

  type ay
  val ay: Language { type Code = ay } = Coded[ay](t"ay", t"Aymara")

  type az
  val az: Language { type Code = az } = Coded[az](t"az", t"Azerbaijani")

  type ba
  val ba: Language { type Code = ba } = Coded[ba](t"ba", t"Bashkir")

  type be
  val be: Language { type Code = be } = Coded[be](t"be", t"Belarusian")

  type bg
  val bg: Language { type Code = bg } = Coded[bg](t"bg", t"Bulgarian")

  type bi
  val bi: Language { type Code = bi } = Coded[bi](t"bi", t"Bislama")

  type bm
  val bm: Language { type Code = bm } = Coded[bm](t"bm", t"Bambara")

  type bn
  val bn: Language { type Code = bn } = Coded[bn](t"bn", t"Bengali")

  type bo
  val bo: Language { type Code = bo } = Coded[bo](t"bo", t"Tibetan")

  type br
  val br: Language { type Code = br } = Coded[br](t"br", t"Breton")

  type bs
  val bs: Language { type Code = bs } = Coded[bs](t"bs", t"Bosnian")

  type ca
  val ca: Language { type Code = ca } = Coded[ca](t"ca", t"Catalan")

  type ce
  val ce: Language { type Code = ce } = Coded[ce](t"ce", t"Chechen")

  type ch
  val ch: Language { type Code = ch } = Coded[ch](t"ch", t"Chamorro")

  type co
  val co: Language { type Code = co } = Coded[co](t"co", t"Corsican")

  type cr
  val cr: Language { type Code = cr } = Coded[cr](t"cr", t"Cree")

  type cs
  val cs: Language { type Code = cs } = Coded[cs](t"cs", t"Czech")

  type cu
  val cu: Language { type Code = cu } = Coded[cu](t"cu", t"Church Slavic")

  type cv
  val cv: Language { type Code = cv } = Coded[cv](t"cv", t"Chuvash")

  type cy
  val cy: Language { type Code = cy } = Coded[cy](t"cy", t"Welsh")

  type da
  val da: Language { type Code = da } = Coded[da](t"da", t"Danish")

  type de
  val de: Language { type Code = de } = Coded[de](t"de", t"German")

  type dv
  val dv: Language { type Code = dv } = Coded[dv](t"dv", t"Dhivehi")

  type dz
  val dz: Language { type Code = dz } = Coded[dz](t"dz", t"Dzongkha")

  type ee
  val ee: Language { type Code = ee } = Coded[ee](t"ee", t"Ewe")

  type el
  val el: Language { type Code = el } = Coded[el](t"el", t"Modern Greek (1453-)")

  type en
  val en: Language { type Code = en } = Coded[en](t"en", t"English")

  type eo
  val eo: Language { type Code = eo } = Coded[eo](t"eo", t"Esperanto")

  type es
  val es: Language { type Code = es } = Coded[es](t"es", t"Spanish")

  type et
  val et: Language { type Code = et } = Coded[et](t"et", t"Estonian")

  type eu
  val eu: Language { type Code = eu } = Coded[eu](t"eu", t"Basque")

  type fa
  val fa: Language { type Code = fa } = Coded[fa](t"fa", t"Persian")

  type ff
  val ff: Language { type Code = ff } = Coded[ff](t"ff", t"Fulah")

  type fi
  val fi: Language { type Code = fi } = Coded[fi](t"fi", t"Finnish")

  type fj
  val fj: Language { type Code = fj } = Coded[fj](t"fj", t"Fijian")

  type fo
  val fo: Language { type Code = fo } = Coded[fo](t"fo", t"Faroese")

  type fr
  val fr: Language { type Code = fr } = Coded[fr](t"fr", t"French")

  type fy
  val fy: Language { type Code = fy } = Coded[fy](t"fy", t"Western Frisian")

  type ga
  val ga: Language { type Code = ga } = Coded[ga](t"ga", t"Irish")

  type gd
  val gd: Language { type Code = gd } = Coded[gd](t"gd", t"Scottish Gaelic")

  type gl
  val gl: Language { type Code = gl } = Coded[gl](t"gl", t"Galician")

  type gn
  val gn: Language { type Code = gn } = Coded[gn](t"gn", t"Guarani")

  type gu
  val gu: Language { type Code = gu } = Coded[gu](t"gu", t"Gujarati")

  type gv
  val gv: Language { type Code = gv } = Coded[gv](t"gv", t"Manx")

  type ha
  val ha: Language { type Code = ha } = Coded[ha](t"ha", t"Hausa")

  type he
  val he: Language { type Code = he } = Coded[he](t"he", t"Hebrew")

  type hi
  val hi: Language { type Code = hi } = Coded[hi](t"hi", t"Hindi")

  type ho
  val ho: Language { type Code = ho } = Coded[ho](t"ho", t"Hiri Motu")

  type hr
  val hr: Language { type Code = hr } = Coded[hr](t"hr", t"Croatian")

  type ht
  val ht: Language { type Code = ht } = Coded[ht](t"ht", t"Haitian")

  type hu
  val hu: Language { type Code = hu } = Coded[hu](t"hu", t"Hungarian")

  type hy
  val hy: Language { type Code = hy } = Coded[hy](t"hy", t"Armenian")

  type hz
  val hz: Language { type Code = hz } = Coded[hz](t"hz", t"Herero")

  type ia
  val ia: Language { type Code = ia } = Coded[ia](t"ia", t"Interlingua (IALA)")

  type id
  val id: Language { type Code = id } = Coded[id](t"id", t"Indonesian")

  type ie
  val ie: Language { type Code = ie } = Coded[ie](t"ie", t"Interlingue")

  type ig
  val ig: Language { type Code = ig } = Coded[ig](t"ig", t"Igbo")

  type ii
  val ii: Language { type Code = ii } = Coded[ii](t"ii", t"Sichuan Yi")

  type ik
  val ik: Language { type Code = ik } = Coded[ik](t"ik", t"Inupiaq")

  type io
  val io: Language { type Code = io } = Coded[io](t"io", t"Ido")

  type is
  val is: Language { type Code = is } = Coded[is](t"is", t"Icelandic")

  type it
  val it: Language { type Code = it } = Coded[it](t"it", t"Italian")

  type iu
  val iu: Language { type Code = iu } = Coded[iu](t"iu", t"Canadian Inuktut")

  type ja
  val ja: Language { type Code = ja } = Coded[ja](t"ja", t"Japanese")

  type jv
  val jv: Language { type Code = jv } = Coded[jv](t"jv", t"Javanese")

  type ka
  val ka: Language { type Code = ka } = Coded[ka](t"ka", t"Georgian")

  type kg
  val kg: Language { type Code = kg } = Coded[kg](t"kg", t"Kongo")

  type ki
  val ki: Language { type Code = ki } = Coded[ki](t"ki", t"Kikuyu")

  type kj
  val kj: Language { type Code = kj } = Coded[kj](t"kj", t"Kuanyama")

  type kk
  val kk: Language { type Code = kk } = Coded[kk](t"kk", t"Kazakh")

  type kl
  val kl: Language { type Code = kl } = Coded[kl](t"kl", t"Kalaallisut")

  type km
  val km: Language { type Code = km } = Coded[km](t"km", t"Khmer")

  type kn
  val kn: Language { type Code = kn } = Coded[kn](t"kn", t"Kannada")

  type ko
  val ko: Language { type Code = ko } = Coded[ko](t"ko", t"Korean")

  type kr
  val kr: Language { type Code = kr } = Coded[kr](t"kr", t"Kanuri")

  type ks
  val ks: Language { type Code = ks } = Coded[ks](t"ks", t"Kashmiri")

  type ku
  val ku: Language { type Code = ku } = Coded[ku](t"ku", t"Kurdish")

  type kv
  val kv: Language { type Code = kv } = Coded[kv](t"kv", t"Komi")

  type kw
  val kw: Language { type Code = kw } = Coded[kw](t"kw", t"Cornish")

  type ky
  val ky: Language { type Code = ky } = Coded[ky](t"ky", t"Kirghiz")

  type la
  val la: Language { type Code = la } = Coded[la](t"la", t"Latin")

  type lb
  val lb: Language { type Code = lb } = Coded[lb](t"lb", t"Luxembourgish")

  type lg
  val lg: Language { type Code = lg } = Coded[lg](t"lg", t"Ganda")

  type li
  val li: Language { type Code = li } = Coded[li](t"li", t"Limburgan")

  type ln
  val ln: Language { type Code = ln } = Coded[ln](t"ln", t"Lingala")

  type lo
  val lo: Language { type Code = lo } = Coded[lo](t"lo", t"Lao")

  type lt
  val lt: Language { type Code = lt } = Coded[lt](t"lt", t"Lithuanian")

  type lu
  val lu: Language { type Code = lu } = Coded[lu](t"lu", t"Luba-Katanga")

  type lv
  val lv: Language { type Code = lv } = Coded[lv](t"lv", t"Latvian")

  type mg
  val mg: Language { type Code = mg } = Coded[mg](t"mg", t"Malagasy")

  type mh
  val mh: Language { type Code = mh } = Coded[mh](t"mh", t"Marshallese")

  type mi
  val mi: Language { type Code = mi } = Coded[mi](t"mi", t"Maori")

  type mk
  val mk: Language { type Code = mk } = Coded[mk](t"mk", t"Macedonian")

  type ml
  val ml: Language { type Code = ml } = Coded[ml](t"ml", t"Malayalam")

  type mn
  val mn: Language { type Code = mn } = Coded[mn](t"mn", t"Mongolian")

  type mr
  val mr: Language { type Code = mr } = Coded[mr](t"mr", t"Marathi")

  type ms
  val ms: Language { type Code = ms } = Coded[ms](t"ms", t"Malay (macrolanguage)")

  type mt
  val mt: Language { type Code = mt } = Coded[mt](t"mt", t"Maltese")

  type my
  val my: Language { type Code = my } = Coded[my](t"my", t"Burmese")

  type na
  val na: Language { type Code = na } = Coded[na](t"na", t"Nauru")

  type nb
  val nb: Language { type Code = nb } = Coded[nb](t"nb", t"Norwegian Bokmål")

  type nd
  val nd: Language { type Code = nd } = Coded[nd](t"nd", t"North Ndebele")

  type ne
  val ne: Language { type Code = ne } = Coded[ne](t"ne", t"Nepali (macrolanguage)")

  type ng
  val ng: Language { type Code = ng } = Coded[ng](t"ng", t"Ndonga")

  type nl
  val nl: Language { type Code = nl } = Coded[nl](t"nl", t"Dutch")

  type nn
  val nn: Language { type Code = nn } = Coded[nn](t"nn", t"Norwegian Nynorsk")

  type no
  val no: Language { type Code = no } = Coded[no](t"no", t"Norwegian")

  type nr
  val nr: Language { type Code = nr } = Coded[nr](t"nr", t"South Ndebele")

  type nv
  val nv: Language { type Code = nv } = Coded[nv](t"nv", t"Navajo")

  type ny
  val ny: Language { type Code = ny } = Coded[ny](t"ny", t"Chichewa")

  type oc
  val oc: Language { type Code = oc } = Coded[oc](t"oc", t"Occitan (post 1500)")

  type oj
  val oj: Language { type Code = oj } = Coded[oj](t"oj", t"Ojibwa")

  type om
  val om: Language { type Code = om } = Coded[om](t"om", t"Oromo")

  type or
  val or: Language { type Code = or } = Coded[or](t"or", t"Oriya (macrolanguage)")

  type os
  val os: Language { type Code = os } = Coded[os](t"os", t"Iron Ossetic")

  type pa
  val pa: Language { type Code = pa } = Coded[pa](t"pa", t"Panjabi")

  type pi
  val pi: Language { type Code = pi } = Coded[pi](t"pi", t"Pali")

  type pl
  val pl: Language { type Code = pl } = Coded[pl](t"pl", t"Polish")

  type ps
  val ps: Language { type Code = ps } = Coded[ps](t"ps", t"Pushto")

  type pt
  val pt: Language { type Code = pt } = Coded[pt](t"pt", t"Portuguese")

  type qu
  val qu: Language { type Code = qu } = Coded[qu](t"qu", t"Quechua")

  type rm
  val rm: Language { type Code = rm } = Coded[rm](t"rm", t"Romansh")

  type rn
  val rn: Language { type Code = rn } = Coded[rn](t"rn", t"Rundi")

  type ro
  val ro: Language { type Code = ro } = Coded[ro](t"ro", t"Romanian")

  type ru
  val ru: Language { type Code = ru } = Coded[ru](t"ru", t"Russian")

  type rw
  val rw: Language { type Code = rw } = Coded[rw](t"rw", t"Kinyarwanda")

  type sa
  val sa: Language { type Code = sa } = Coded[sa](t"sa", t"Sanskrit")

  type sc
  val sc: Language { type Code = sc } = Coded[sc](t"sc", t"Sardinian")

  type sd
  val sd: Language { type Code = sd } = Coded[sd](t"sd", t"Sindhi")

  type se
  val se: Language { type Code = se } = Coded[se](t"se", t"Northern Sami")

  type sg
  val sg: Language { type Code = sg } = Coded[sg](t"sg", t"Sango")

  type sh
  val sh: Language { type Code = sh } = Coded[sh](t"sh", t"Serbo-Croatian")

  type si
  val si: Language { type Code = si } = Coded[si](t"si", t"Sinhala")

  type sk
  val sk: Language { type Code = sk } = Coded[sk](t"sk", t"Slovak")

  type sl
  val sl: Language { type Code = sl } = Coded[sl](t"sl", t"Slovenian")

  type sm
  val sm: Language { type Code = sm } = Coded[sm](t"sm", t"Samoan")

  type sn
  val sn: Language { type Code = sn } = Coded[sn](t"sn", t"Shona")

  type so
  val so: Language { type Code = so } = Coded[so](t"so", t"Somali")

  type sq
  val sq: Language { type Code = sq } = Coded[sq](t"sq", t"Albanian")

  type sr
  val sr: Language { type Code = sr } = Coded[sr](t"sr", t"Serbian")

  type ss
  val ss: Language { type Code = ss } = Coded[ss](t"ss", t"Swati")

  type st
  val st: Language { type Code = st } = Coded[st](t"st", t"Southern Sotho")

  type su
  val su: Language { type Code = su } = Coded[su](t"su", t"Sundanese")

  type sv
  val sv: Language { type Code = sv } = Coded[sv](t"sv", t"Swedish")

  type sw
  val sw: Language { type Code = sw } = Coded[sw](t"sw", t"Swahili (macrolanguage)")

  type ta
  val ta: Language { type Code = ta } = Coded[ta](t"ta", t"Tamil")

  type te
  val te: Language { type Code = te } = Coded[te](t"te", t"Telugu")

  type tg
  val tg: Language { type Code = tg } = Coded[tg](t"tg", t"Tajik")

  type th
  val th: Language { type Code = th } = Coded[th](t"th", t"Thai")

  type ti
  val ti: Language { type Code = ti } = Coded[ti](t"ti", t"Tigrinya")

  type tk
  val tk: Language { type Code = tk } = Coded[tk](t"tk", t"Turkmen")

  type tl
  val tl: Language { type Code = tl } = Coded[tl](t"tl", t"Tagalog")

  type tn
  val tn: Language { type Code = tn } = Coded[tn](t"tn", t"Tswana")

  type to
  val to: Language { type Code = to } = Coded[to](t"to", t"Tonga (Tonga Islands)")

  type tr
  val tr: Language { type Code = tr } = Coded[tr](t"tr", t"Turkish")

  type ts
  val ts: Language { type Code = ts } = Coded[ts](t"ts", t"Tsonga")

  type tt
  val tt: Language { type Code = tt } = Coded[tt](t"tt", t"Tatar")

  type tw
  val tw: Language { type Code = tw } = Coded[tw](t"tw", t"Twi")

  type ty
  val ty: Language { type Code = ty } = Coded[ty](t"ty", t"Tahitian")

  type ug
  val ug: Language { type Code = ug } = Coded[ug](t"ug", t"Uighur")

  type uk
  val uk: Language { type Code = uk } = Coded[uk](t"uk", t"Ukrainian")

  type ur
  val ur: Language { type Code = ur } = Coded[ur](t"ur", t"Urdu")

  type uz
  val uz: Language { type Code = uz } = Coded[uz](t"uz", t"Uzbek")

  type ve
  val ve: Language { type Code = ve } = Coded[ve](t"ve", t"Venda")

  type vi
  val vi: Language { type Code = vi } = Coded[vi](t"vi", t"Vietnamese")

  type vo
  val vo: Language { type Code = vo } = Coded[vo](t"vo", t"Volapük")

  type wa
  val wa: Language { type Code = wa } = Coded[wa](t"wa", t"Walloon")

  type wo
  val wo: Language { type Code = wo } = Coded[wo](t"wo", t"Wolof")

  type xh
  val xh: Language { type Code = xh } = Coded[xh](t"xh", t"Xhosa")

  type yi
  val yi: Language { type Code = yi } = Coded[yi](t"yi", t"Yiddish")

  type yo
  val yo: Language { type Code = yo } = Coded[yo](t"yo", t"Yoruba")

  type za
  val za: Language { type Code = za } = Coded[za](t"za", t"Zhuang")

  type zh
  val zh: Language { type Code = zh } = Coded[zh](t"zh", t"Chinese")

  type zu
  val zu: Language { type Code = zu } = Coded[zu](t"zu", t"Zulu")
