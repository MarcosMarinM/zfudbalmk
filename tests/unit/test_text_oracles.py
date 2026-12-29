"""Unit tests for clock, text normalization, transliteration, minutes, collation, and safe JSON."""
from __future__ import annotations

from datetime import date

import pytest

from zfudbalmk.clock import Clock, obtener_temporada_actual
from zfudbalmk.site.escape import escape_html_attr, escape_html_text, json_dumps_safe
from zfudbalmk.text import (
    calcular_minuto_sort,
    cyr_to_lat_diacritics,
    formatear_minuto_partido,
    generar_id_seguro,
    generar_terminos_busqueda,
    is_latin,
    latin_to_cyrillic_pipeline,
    minuto_jugado_descanso,
    reordenar_nombre_idempotente,
    sort_mk,
)


def test_generar_id_seguro_cyrillic_and_diacritics() -> None:
    assert generar_id_seguro(None) is None
    assert generar_id_seguro("Скопје 2014") == "skopje_2014"
    assert generar_id_seguro("Љуботен") == "ljuboten"
    assert generar_id_seguro("Ѓорѓиоска Блажеска") == "gjorgjioska_blazeska"
    assert generar_id_seguro("АС Јунајтед", {"ас јунајтед": "AS United"}) == "as_united"
    # Turkish dotless ı, dotted İ, Welsh ŵ/ŷ, Polish ż
    assert generar_id_seguro("Aleyna Yıldız") == "aleyna_yildiz"
    assert generar_id_seguro("Sevim İlyaz") == "sevim_ilyaz"
    assert generar_id_seguro("Aŵ Bŷ Cż") == "aw_by_cz"
    assert generar_id_seguro("  Foo / Bar  ") == "foo_bar"


def test_latin_to_cyrillic_and_back() -> None:
    assert is_latin("Skopje") is True
    assert is_latin("Скопје") is False
    assert is_latin("12345") is False
    assert latin_to_cyrillic_pipeline("Skopje") == "Скопје"
    assert latin_to_cyrillic_pipeline("Ljuboten") == "Љуботен"
    assert cyr_to_lat_diacritics("Каменица Саса") == "Kamenica Sasa"
    assert cyr_to_lat_diacritics("Шкендија") == "Škendija"
    assert cyr_to_lat_diacritics("Љуботен") == "Ljuboten"


def test_generar_terminos_busqueda() -> None:
    terms = generar_terminos_busqueda("Шкендија Тетово")
    assert "skendija" in terms
    assert "tetovo" in terms
    assert generar_terminos_busqueda("Aleyna Yıldız") != ""


def test_minutes_formatting_sorting_and_extra_time() -> None:
    assert formatear_minuto_partido(None) == "По натпреварот"
    assert formatear_minuto_partido(45) == "45"
    assert formatear_minuto_partido(451) == "45+1"
    assert formatear_minuto_partido(904) == "90+4"
    assert formatear_minuto_partido(9012) == "90+12"
    # Extra-time 3-digit stoppage bases
    assert formatear_minuto_partido(1051) == "105+1"
    assert formatear_minuto_partido(10512) == "105+12"
    assert formatear_minuto_partido(1202) == "120+2"

    assert calcular_minuto_sort(None) == 999.0
    assert calcular_minuto_sort(90) == 90.0
    assert calcular_minuto_sort(904) == pytest.approx(90.004)
    assert calcular_minuto_sort(1051) == pytest.approx(105.001)
    assert calcular_minuto_sort(1202) == pytest.approx(120.002)
    assert calcular_minuto_sort(105) < calcular_minuto_sort(1051) < calcular_minuto_sort(106)
    assert calcular_minuto_sort(120) < calcular_minuto_sort(1202) < calcular_minuto_sort(None)

    assert minuto_jugado_descanso(31, 60) == 30
    assert minuto_jugado_descanso(41, 80) == 40
    assert minuto_jugado_descanso(46, 90) == 45
    assert minuto_jugado_descanso(47, 90) == 47
    assert minuto_jugado_descanso(None, 90) is None


def test_mk_collation_order() -> None:
    sample = ["Шкендија", "Атлетико", "Љуботен", "Ѓорче", "Борец", "Џи-Џи", "Вардар"]
    ordered = sort_mk(sample)
    assert ordered.index("Атлетико") < ordered.index("Борец") < ordered.index("Вардар")
    assert ordered.index("Вардар") < ordered.index("Ѓорче") < ordered.index("Љуботен")
    assert ordered.index("Љуботен") < ordered.index("Џи-Џи") < ordered.index("Шкендија")


def test_temporada_actual_boundary() -> None:
    assert obtener_temporada_actual(date(2026, 7, 31)) == "25/26"
    assert obtener_temporada_actual(date(2026, 8, 1)) == "26/27"
    assert Clock.fixed("2026-12-28T12:00:00+01:00").current_season() == "26/27"


def test_reordenar_nombre_idempotente_two_and_three_word_names() -> None:
    assert reordenar_nombre_idempotente(None) is None
    assert reordenar_nombre_idempotente("Ангела") == "Ангела"
    assert reordenar_nombre_idempotente("Стојанова Ана") == "Ана Стојанова"

    # 3-word SURNAME FIRST1 FIRST2 -> FIRST1 FIRST2 SURNAME
    assert reordenar_nombre_idempotente("Цветкоска Ана Марија") == "Ана Марија Цветкоска"
    assert reordenar_nombre_idempotente("Здравковска Ана Марија") == "Ана Марија Здравковска"
    assert reordenar_nombre_idempotente("Марковска Симона Јована") == "Симона Јована Марковска"
    assert reordenar_nombre_idempotente("Горгиоски Киара Викторија") == "Киара Викторија Горгиоски"
    assert reordenar_nombre_idempotente("Зврлевска Јана Љуба") == "Јана Љуба Зврлевска"
    assert reordenar_nombre_idempotente("Шаханска Роксана Владимирова") == "Роксана Владимирова Шаханска"

    # 3-word SURNAME1 SURNAME2 FIRST -> FIRST SURNAME1 SURNAME2
    assert reordenar_nombre_idempotente("Ѓорѓиоска Блажеска Јована") == "Јована Ѓорѓиоска Блажеска"
    assert reordenar_nombre_idempotente("Соклевска Илиевски Елена") == "Елена Соклевска Илиевски"
    assert reordenar_nombre_idempotente("Спиркоска Тофилоска Весна") == "Весна Спиркоска Тофилоска"
    assert reordenar_nombre_idempotente("Илиева Кочанковска Анастасија") == "Анастасија Илиева Кочанковска"
    assert reordenar_nombre_idempotente("Поп Костов Илија") == "Илија Поп Костов"
    assert reordenar_nombre_idempotente("А Б В") == "В А Б"


def test_html_and_script_safe_json_escaping() -> None:
    assert escape_html_text("A & <B>") == "A &amp; &lt;B&gt;"
    assert escape_html_attr('x="1"\'2\'') == "x=&quot;1&quot;&#39;2&#39;"

    dumped = json_dumps_safe({"x": "</script><script>alert(1)</script>", "n": 3.0, "bad": float("nan")})
    assert "</script>" not in dumped
    assert "<\\/script>" in dumped
    assert '"n":3' in dumped
    assert '"bad":null' in dumped
