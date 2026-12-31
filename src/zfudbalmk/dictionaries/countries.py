"""Country name resolution, national team tournament naming, and NT category rules."""
from __future__ import annotations

import re
import unicodedata
from datetime import date

from .models import CountryCodeEntry

MAKEDONIJA_MK = "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430"
REPREZENTACIJA_MK = "\u0420\u0435\u043f\u0440\u0435\u0437\u0435\u043d\u0442\u0430\u0446\u0438\u0458\u0430"

NT_CATEGORIES_ORDER: tuple[str, ...] = ("A", "U-19", "U-17", "U-16", "U-15")

_NT_CAT_LABELS: dict[str, dict[str, str]] = {
    "A": {"mk": "\u0410-\u0441\u0435\u043b\u0435\u043a\u0446\u0438\u0458\u0430", "sq": "Komb\u00ebtarja A", "es": "Absoluta (A)", "en": "Senior (A)"},
    "U-19": {"mk": "\u0423-19", "sq": "U-19", "es": "Sub-19", "en": "U-19"},
    "U-17": {"mk": "\u0423-17", "sq": "U-17", "es": "Sub-17", "en": "U-17"},
    "U-16": {"mk": "\u0423-16", "sq": "U-16", "es": "Sub-16", "en": "U-16"},
    "U-15": {"mk": "\u0423-15", "sq": "U-15", "es": "Sub-15", "en": "U-15"},
}

# Explicit aliases covering Comet English variants, Macedonian Latin spellings,
# Comet typos (Lichtenstein, Rusia, Italia, Hungria, Bosnia-Herzegovina),
# and ffm.mk najava's mechanical English->Cyrillic transliterations.
_COUNTRY_ALIASES_ISO: dict[str, str] = {
    # Macedonia (NEVER "North" in display!)
    "macedonia": "mk",
    "north macedonia": "mk",
    "fyr macedonia": "mk",
    "fyrom": "mk",
    "f.y.r. macedonia": "mk",
    "republic of macedonia": "mk",
    "republic of north macedonia": "mk",
    "makedonija": "mk",
    "македонија": "mk",
    "мацедониа": "mk",
    "северна македонија": "mk",
    "нортх мацедониа": "mk",
    "мкд": "mk",
    "mkd": "mk",
    # UEFA & FIFA countries (aliases, typos, Macedonian Latin, najava Cyrillic)
    "albania": "al",
    "albanija": "al",
    "албанија": "al",
    "албаниа": "al",
    "andorra": "ad",
    "andora": "ad",
    "андора": "ad",
    "андорра": "ad",
    "armenia": "am",
    "ermenija": "am",
    "ерменија": "am",
    "армениа": "am",
    "austria": "at",
    "avstrija": "at",
    "австрија": "at",
    "аустриа": "at",
    "azerbaijan": "az",
    "azerbejdzan": "az",
    "азербејџан": "az",
    "азербаијан": "az",
    "азербаиyан": "az",
    "belarus": "by",
    "belorussia": "by",
    "belorusija": "by",
    "белорусија": "by",
    "беларус": "by",
    "belgium": "be",
    "belgija": "be",
    "белгија": "be",
    "белгиум": "be",
    "bosnia and herzegovina": "ba",
    "bosnia & herzegovina": "ba",
    "bosnia-herzegovina": "ba",
    "bosnia herzegovina": "ba",
    "bosna i hercegovina": "ba",
    "босна и херцеговина": "ba",
    "босниа анд херзеговина": "ba",
    "босниа-херзеговина": "ba",
    "bulgaria": "bg",
    "bugarija": "bg",
    "бугарија": "bg",
    "булгариа": "bg",
    "croatia": "hr",
    "hrvatska": "hr",
    "хрватска": "hr",
    "цроатиа": "hr",
    "cроатиа": "hr",
    "cyprus": "cy",
    "kipar": "cy",
    "кипар": "cy",
    "цyпрус": "cy",
    "cипрус": "cy",
    "czechia": "cz",
    "czech republic": "cz",
    "ceska": "cz",
    "чешка": "cz",
    "цзецх републиц": "cz",
    "цзецхиа": "cz",
    "denmark": "dk",
    "danska": "dk",
    "данска": "dk",
    "денмарк": "dk",
    "england": "gb-eng",
    "anglija": "gb-eng",
    "англија": "gb-eng",
    "енгланд": "gb-eng",
    "estonia": "ee",
    "estonija": "ee",
    "естонија": "ee",
    "естониа": "ee",
    "faroe islands": "fo",
    "farski ostrovi": "fo",
    "фарски острови": "fo",
    "фарое исландс": "fo",
    "finland": "fi",
    "finska": "fi",
    "финска": "fi",
    "финланд": "fi",
    "france": "fr",
    "francija": "fr",
    "франција": "fr",
    "франце": "fr",
    "франcе": "fr",
    "georgia": "ge",
    "gruzija": "ge",
    "грузија": "ge",
    "георгиа": "ge",
    "germany": "de",
    "germanija": "de",
    "германија": "de",
    "германy": "de",
    "gibraltar": "gi",
    "гибралтар": "gi",
    "greece": "gr",
    "grcija": "gr",
    "грција": "gr",
    "грееце": "gr",
    "грееcе": "gr",
    "hungary": "hu",
    "hungria": "hu",
    "ungarija": "hu",
    "унгарија": "hu",
    "хунгарy": "hu",
    "хунгриа": "hu",
    "iceland": "is",
    "island": "is",
    "исланд": "is",
    "ицеланд": "is",
    "иcеланд": "is",
    "ireland": "ie",
    "republic of ireland": "ie",
    "irska": "ie",
    "ирска": "ie",
    "иреланд": "ie",
    "републиц оф иреланд": "ie",
    "републиc оф иреланд": "ie",
    "israel": "il",
    "izrael": "il",
    "израел": "il",
    "исраел": "il",
    "italy": "it",
    "italia": "it",
    "italija": "it",
    "италија": "it",
    "италy": "it",
    "италиа": "it",
    "kazakhstan": "kz",
    "kazahstan": "kz",
    "казахстан": "kz",
    "казакхстан": "kz",
    "kosovo": "xk",
    "косово": "xk",
    "latvia": "lv",
    "latvija": "lv",
    "letonija": "lv",
    "латвија": "lv",
    "латвиа": "lv",
    "летонија": "lv",
    "liechtenstein": "li",
    "lichtenstein": "li",
    "lihtenstajn": "li",
    "лихтенштајн": "li",
    "лиецхтенстеин": "li",
    "лицхтенстеин": "li",
    "lithuania": "lt",
    "litvanija": "lt",
    "литванија": "lt",
    "литхуаниа": "lt",
    "luxembourg": "lu",
    "luksemburg": "lu",
    "луксембург": "lu",
    "луxембоург": "lu",
    "луксембоург": "lu",
    "malta": "mt",
    "малта": "mt",
    "moldova": "md",
    "moldavija": "md",
    "молдавија": "md",
    "молдова": "md",
    "montenegro": "me",
    "crna gora": "me",
    "црна гора": "me",
    "монтенегро": "me",
    "netherlands": "nl",
    "the netherlands": "nl",
    "holandija": "nl",
    "холандија": "nl",
    "нетхерландс": "nl",
    "northern ireland": "gb-nir",
    "severna irska": "gb-nir",
    "северна ирска": "gb-nir",
    "нортхерн иреланд": "gb-nir",
    "norway": "no",
    "norveska": "no",
    "норвешка": "no",
    "норwаy": "no",
    "норвај": "no",
    "poland": "pl",
    "polska": "pl",
    "полска": "pl",
    "поланд": "pl",
    "portugal": "pt",
    "portugalija": "pt",
    "португалија": "pt",
    "португал": "pt",
    "romania": "ro",
    "romanija": "ro",
    "романија": "ro",
    "романиа": "ro",
    "russia": "ru",
    "rusia": "ru",
    "russian federation": "ru",
    "rusija": "ru",
    "русија": "ru",
    "руссиа": "ru",
    "русиа": "ru",
    "san marino": "sm",
    "сан марино": "sm",
    "scotland": "gb-sct",
    "skotska": "gb-sct",
    "шкотска": "gb-sct",
    "сцотланд": "gb-sct",
    "сcотланд": "gb-sct",
    "serbia": "rs",
    "srbija": "rs",
    "србија": "rs",
    "сербиа": "rs",
    "serbia and montenegro": "rs",
    "slovakia": "sk",
    "slovak republic": "sk",
    "slovacka": "sk",
    "словачка": "sk",
    "словакиа": "sk",
    "slovenia": "si",
    "slovenija": "si",
    "словенија": "si",
    "словениа": "si",
    "spain": "es-variant",
    "spanija": "es-variant",
    "шпанија": "es-variant",
    "спаин": "es-variant",
    "sweden": "se",
    "svedska": "se",
    "шведска": "se",
    "сwеден": "se",
    "сведен": "se",
    "switzerland": "ch",
    "svajcarija": "ch",
    "швајцарија": "ch",
    "сwитзерланд": "ch",
    "свитзерланд": "ch",
    "turkey": "tr",
    "turkiye": "tr",
    "türkiye": "tr",
    "turcija": "tr",
    "турција": "tr",
    "туркеy": "tr",
    "туркеј": "tr",
    "ukraine": "ua",
    "ukraina": "ua",
    "украина": "ua",
    "украине": "ua",
    "wales": "gb-wls",
    "vels": "gb-wls",
    "велс": "gb-wls",
    "wалес": "gb-wls",
    "валес": "gb-wls",
    "zambia": "zm",
    "zambija": "zm",
    "замбија": "zm",
    "замбиа": "zm",
    "egypt": "eg",
    "egipet": "eg",
    "египет": "eg",
    "jordan": "jo",
    "јордан": "jo",
    "iran": "ir",
    "иран": "ir",
    "tunisia": "tn",
    "тунис": "tn",
    "morocco": "ma",
    "мароко": "ma",
    "united states": "us",
    "usa": "us",
    "canada": "ca",
    "australia": "au",
    "brazil": "br",
    "argentina": "ar",
    "mexico": "mx",
    "japan": "jp",
    "china": "cn",
    "south africa": "za",
}

_RE_WS = re.compile(r"\s+")
_RE_COUNTRY_PAREN_SUFFIX = re.compile(r"\s*\([A-Za-z\s-]{2,36}\)\s*$")
_RE_GRP = re.compile(
    r"(?:^|[\s-])(?:(?:L([ABC]))?Grp|Group|Gp|Gr|G)\s*([A-Z]?\d+|[A-Z])\s*$",
    re.IGNORECASE,
)
_GRP_LAT_TO_CYR: dict[str, str] = {
    "A": "\u0410",
    "B": "\u0411",
    "C": "\u0426",
    "D": "\u0414",
    "E": "\u0415",
    "F": "\u0424",
    "G": "\u0413",
    "H": "\u0425",
    "I": "\u0418",
    "J": "\u0408",
    "K": "\u041a",
    "L": "\u041b",
}


def _strip_accents_lower(text: str) -> str:
    s = unicodedata.normalize("NFKD", text)
    s = "".join(ch for ch in s if not unicodedata.combining(ch))
    return _RE_WS.sub(" ", s).strip().lower()


def build_country_resolver_maps(
    country_codes: list[CountryCodeEntry],
    country_translations: list[dict[str, str | None]],
) -> tuple[dict[str, str], dict[str, str]]:
    """Build `(name_key -> iso, iso -> mk_name)` lookup dicts."""
    iso_to_mk: dict[str, str] = {"mk": MAKEDONIJA_MK}
    name_to_iso: dict[str, str] = dict(_COUNTRY_ALIASES_ISO)

    for row in country_translations:
        iso = (row.get("key") or "").strip().lower()
        mk = (row.get("mk") or "").strip()
        if iso and mk:
            iso_to_mk[iso] = mk
            for lg in ("mk", "sq", "es", "en"):
                v = (row.get(lg) or "").strip()
                if v:
                    k_raw = _RE_WS.sub(" ", v).lower()
                    k_ascii = _strip_accents_lower(v)
                    name_to_iso.setdefault(k_raw, iso)
                    name_to_iso.setdefault(k_ascii, iso)

    for cc in country_codes:
        iso = cc.codigo_iso.strip().lower()
        if not iso:
            continue
        for cand in (cc.nombre_ingles, cc.nombre_macedonio):
            if cand and cand.strip():
                k_raw = _RE_WS.sub(" ", cand).lower()
                k_ascii = _strip_accents_lower(cand)
                name_to_iso.setdefault(k_raw, iso)
                name_to_iso.setdefault(k_ascii, iso)

    return name_to_iso, iso_to_mk


def resolve_country_iso_mk(
    raw_name: str | None,
    name_to_iso: dict[str, str],
    iso_to_mk: dict[str, str],
) -> tuple[str | None, str | None]:
    """Resolve any country string variant to `(iso, canonical_mk_name)`."""
    if not raw_name or not str(raw_name).strip():
        return None, None
    s = _RE_WS.sub(" ", str(raw_name)).strip()
    # Strip trailing FIFA/UEFA code or gender suffixes like "Macedonia (W)"
    s_clean = re.sub(r"\s*\((?:W|U-?\d+|A)\)\s*$", "", s, flags=re.IGNORECASE).strip()
    for cand in (s_clean.lower(), _strip_accents_lower(s_clean)):
        iso = name_to_iso.get(cand)
        if iso is not None:
            return iso, iso_to_mk.get(iso, s_clean)
    return None, None


def is_macedonia_team(
    raw_name: str | None,
    name_to_iso: dict[str, str] | None = None,
    iso_to_mk: dict[str, str] | None = None,
) -> bool:
    """Return True if `raw_name` refers to Macedonia's national team."""
    if not raw_name:
        return False
    s = _RE_WS.sub(" ", str(raw_name)).strip().lower()
    if s in (
        "македонија",
        "мацедониа",
        "macedonia",
        "north macedonia",
        "fyr macedonia",
        "makedonija",
        "северна македонија",
    ):
        return True
    if name_to_iso and iso_to_mk:
        iso, _ = resolve_country_iso_mk(raw_name, name_to_iso, iso_to_mk)
        return iso == "mk"
    return False


def nt_category_label(cat: str, lang: str) -> str:
    return _NT_CAT_LABELS.get(cat, {}).get(lang, cat)


def nt_category_sort_rank(cat: str | None) -> int:
    if not cat:
        return 99
    try:
        return NT_CATEGORIES_ORDER.index(cat)
    except ValueError:
        return 50


def nt_match_duration(categoria: str | None, match_year: int | None = None) -> float:
    """Return true regulation match length in minutes (ignoring Comet's faulty 80-min Senior tags)."""
    cat = (categoria or "").strip().upper()
    if cat in ("A", "U-19"):
        return 90.0
    if cat == "U-17":
        # UEFA WU17 moved from 2x40 to 2x45 from the 2021/22 cycle onward
        if match_year is not None and match_year >= 2022:
            return 90.0
        return 80.0
    if cat in ("U-16", "U-15"):
        return 80.0
    return 90.0


def nt_category_dob_bounds(categoria: str | None, match_year: int | None) -> tuple[date | None, date | None]:
    """Return approximate `(dob_from, dob_to)` eligibility bounds for a youth NT match year."""
    if not categoria or match_year is None:
        return None, None
    cat = categoria.strip().upper()
    # UEFA youth competitions use Jan 1 cutoff of (edition_year - N)
    # Give a 1-year conservative buffer on dob_from since R1 matches happen in autumn of (edition_year - 1)
    max_age_by_cat = {"U-19": 19, "U-17": 17, "U-16": 16, "U-15": 15}
    if cat in max_age_by_cat:
        ma = max_age_by_cat[cat]
        return date(match_year - ma - 1, 1, 1), date(match_year - 11, 12, 31)
    if cat == "A":
        return None, date(match_year - 13, 12, 31)
    return None, None


def format_nt_tournament_names(
    raw_name: str | None,
    *,
    categoria: str = "A",
    tipo: str = "official",
    season_year: str | None = None,
) -> dict[str, str]:
    """Format clean 4-language display names for an international tournament/stage."""
    s = _RE_WS.sub(" ", str(raw_name or "")).strip()
    low = s.lower()

    if tipo == "friendly" or "пријателски" in low or "friendly" in low or "internationals" in low:
        return {
            "mk": "\u041f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438 \u043d\u0430\u0442\u043f\u0440\u0435\u0432\u0430\u0440",
            "sq": "Ndeshje miq\u00ebsore",
            "es": "Partido amistoso",
            "en": "Friendly match",
        }

    # Extract year
    ym = re.search(r"\b(20\d{2})\b", s)
    yr = ym.group(1) if ym else (str(season_year).strip() if season_year else "")

    # Extract group label anchored to the end (e.g., "Grp C6" -> "C6"/"Ц6", "LBGrp3" -> "B3"/"Б3", "GrpG" -> "G"/"Г")
    grp_lat = ""
    gm = _RE_GRP.search(s)
    if gm:
        league_prefix = (gm.group(1) or "").upper()
        g_raw = gm.group(2).strip().upper()
        if league_prefix and not g_raw.startswith(league_prefix):
            grp_lat = f"{league_prefix}{g_raw}"
        else:
            grp_lat = g_raw
    grp_cyr = "".join(_GRP_LAT_TO_CYR.get(ch, ch) for ch in grp_lat)

    def _with_grp(base: dict[str, str]) -> dict[str, str]:
        if not grp_lat:
            return base
        return {
            "mk": f"{base['mk']} ({grp_cyr})",
            "sq": f"{base['sq']} ({grp_lat})",
            "es": f"{base['es']} ({grp_lat})",
            "en": f"{base['en']} ({grp_lat})",
        }

    # 1. UEFA Women's Nations League (tagged inside 2025 WEURO or 2027 WWC in Comet!)
    if "uwnl" in low:
        cycle = "2023/24" if yr == "2025" else ("2025" if yr == "2027" else yr)
        return _with_grp(
            {
                "mk": f"\u041b\u0438\u0433\u0430 \u043d\u0430 \u043d\u0430\u0446\u0438\u0438 {cycle}".strip(),
                "sq": f"Liga e Kombeve {cycle}".strip(),
                "es": f"Liga de Naciones {cycle}".strip(),
                "en": f"UEFA Women's Nations League {cycle}".strip(),
            }
        )

    # 2. UEFA Development Tournament WU-17
    if "dev wu-17" in low or "development tournament" in low:
        return {
            "mk": f"\u0423\u0415\u0424\u0410 \u0420\u0430\u0437\u0432\u043e\u0435\u043d \u0442\u0443\u0440\u043d\u0438\u0440 \u0423-17 {yr}".strip(),
            "sq": f"Turneu Zhvillimor UEFA U-17 {yr}".strip(),
            "es": f"Torneo de Desarrollo UEFA Sub-17 {yr}".strip(),
            "en": f"UEFA U-17 Development Tournament {yr}".strip(),
        }

    # 3. UEFA Women's Under-19 / Under-17 Championship
    if "under-19" in low or categoria == "U-19":
        stage = _extract_youth_stage(low)
        return _with_grp(
            {
                "mk": f"\u0415\u041f \u0423-19 {yr}{stage['mk']}".strip(),
                "sq": f"Euro U-19 {yr}{stage['sq']}".strip(),
                "es": f"Euro Sub-19 {yr}{stage['es']}".strip(),
                "en": f"UEFA WU19 {yr}{stage['en']}".strip(),
            }
        )

    if "under-17" in low or categoria == "U-17":
        stage = _extract_youth_stage(low)
        return _with_grp(
            {
                "mk": f"\u0415\u041f \u0423-17 {yr}{stage['mk']}".strip(),
                "sq": f"Euro U-17 {yr}{stage['sq']}".strip(),
                "es": f"Euro Sub-17 {yr}{stage['es']}".strip(),
                "en": f"UEFA WU17 {yr}{stage['en']}".strip(),
            }
        )

    # 4. FIFA Women's World Cup Qualifiers
    if "world cup" in low:
        return _with_grp(
            {
                "mk": f"\u041a\u0432\u0430\u043b\u0438\u0444\u0438\u043a\u0430\u0446\u0438\u0438 \u0437\u0430 \u0421\u041f {yr}".strip(),
                "sq": f"Kualifikueset Bot\u00ebrori {yr}".strip(),
                "es": f"Clasificaci\u00f3n Mundial {yr}".strip(),
                "en": f"FIFA Women's World Cup {yr} Qualifiers".strip(),
            }
        )

    # 5. UEFA Women's EURO Qualifiers
    if "weuro" in low or "european women's championship" in low:
        yr_disp = "2022" if yr == "2021" else yr
        is_prelim = "preliminary" in low
        st_mk = " \u00b7 \u041f\u0440\u0435\u0442\u043a\u043e\u043b\u043e" if is_prelim else ""
        st_sq = " \u00b7 Raundi paraprak" if is_prelim else ""
        st_es = " \u00b7 Ronda preliminar" if is_prelim else ""
        st_en = " \u00b7 Preliminary round" if is_prelim else ""
        return _with_grp(
            {
                "mk": f"\u041a\u0432\u0430\u043b\u0438\u0444\u0438\u043a\u0430\u0446\u0438\u0438 \u0437\u0430 \u0415\u041f {yr_disp}{st_mk}".strip(),
                "sq": f"Kualifikueset Euro {yr_disp}{st_sq}".strip(),
                "es": f"Clasificaci\u00f3n Eurocopa {yr_disp}{st_es}".strip(),
                "en": f"UEFA Women's EURO {yr_disp} Qualifiers{st_en}".strip(),
            }
        )

    fallback = s or REPREZENTACIJA_MK
    return {"mk": fallback, "sq": fallback, "es": fallback, "en": fallback}


def _extract_youth_stage(low: str) -> dict[str, str]:
    if "final tournament" in low:
        return {
            "mk": " \u00b7 \u0417\u0430\u0432\u0440\u0448\u0435\u043d \u0442\u0443\u0440\u043d\u0438\u0440",
            "sq": " \u00b7 Turneu final",
            "es": " \u00b7 Fase final",
            "en": " \u00b7 Final tournament",
        }
    if "round 2" in low:
        return {
            "mk": " \u00b7 2. \u0440\u0443\u043d\u0434\u0430",
            "sq": " \u00b7 Raundi 2",
            "es": " \u00b7 Ronda 2",
            "en": " \u00b7 Round 2",
        }
    if "round 1" in low:
        return {
            "mk": " \u00b7 1. \u0440\u0443\u043d\u0434\u0430",
            "sq": " \u00b7 Raundi 1",
            "es": " \u00b7 Ronda 1",
            "en": " \u00b7 Round 1",
        }
    if "qualifying" in low:
        return {
            "mk": " \u00b7 \u041a\u0432\u0430\u043b\u0438\u0444\u0438\u043a\u0430\u0446\u0438\u0438",
            "sq": " \u00b7 Kualifikuese",
            "es": " \u00b7 Clasificaci\u00f3n",
            "en": " \u00b7 Qualifying",
        }
    return {"mk": "", "sq": "", "es": "", "en": ""}


def strip_country_code_paren(name: str | None) -> str | None:
    """Strip trailing 3-letter country code like `(Nor)` or `(France)` if desired."""
    if not name:
        return name
    return _RE_COUNTRY_PAREN_SUFFIX.sub("", name).strip()


def is_foreign_country_tagged(name: str | None) -> bool:
    """Return True if a referee/staff string carries a non-Macedonian `(Country)` tag."""
    if not name:
        return False
    m = re.search(r"\(([A-Za-z\s-]+)\)\s*$", name.strip())
    if not m:
        return False
    tag = m.group(1).strip().lower()
    return tag not in ("mkd", "mk", "macedonia", "north macedonia", "fyr macedonia")
