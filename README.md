# A pontosság ára - VAR szakdolgozat (R-kód és adatok)

Ez a tárhely a következő szakdolgozat eredményeinek reprodukálásához szükséges R-kódot és adatokat tartalmazza.

**A pontosság ára. A videóbíró (VAR) hatása a játékidőre és a mérkőzés mint termék minőségére - nemzetközi trendek és a magyar NB I elemzése**

Császár Olivér (Neptun-kód: ZM9T1Q)
Budapesti Corvinus Egyetem, Gazdálkodási és menedzsment BSc, 2026
Konzulens: Ágoston Kolos Csaba

## Tartalom

| Fájl | Leírás |
|---|---|
| `CSASZAR_OLIVER_ZM9T1Q_R_kod.R` | A teljes elemzés R-kódja, a dolgozat 4.1-4.5. alfejezete szerint tagolva |
| `adatok/sb_vb2018_esemenyek.csv.gz`, `adatok/sb_vb2022_esemenyek.csv.gz` | A 2018-as és a 2022-es világbajnokság eseményadatai (StatsBomb nyílt adatok), 4.1. alfejezet. A méretük miatt tömörítve vannak, az R-kód kicsomagolás nélkül beolvassa őket |
| `adatok/mlsz_nb1_nb2_2017-2026.csv` | Saját mérkőzésadatbázis, az NB I és az NB II 2017/18 és 2025/26 közötti mérkőzései (MLSZ Adatbank), 4.3. alfejezet |
| `adatok/mlsz_jb_*.csv` | Az MLSZ Játékvezetői Bizottságának adatai (VAR-ellenőrzések, beavatkozások, súlyos hibák, idők), 4.2. alfejezet |
| `adatok/mlsz_var_koltseg.csv` | A VAR idényenkénti költsége 2021/22 és 2025/26 között, 4.4. alfejezet |

## Futtatás

1. Töltsd le a tárhelyet (Code gomb, majd Download ZIP), és csomagold ki.
2. Nyisd meg a `CSASZAR_OLIVER_ZM9T1Q_R_kod.R` fájlt RStudióban.
3. A kód RStudióban magától a saját mappáját állítja be munkakönyvtárnak, ezért elég a teljes kódot futtatni (Ctrl+Shift+Enter). Ha más környezetből futtatod, a kód elején lévő `setwd(...)` sorban add meg a kicsomagolt mappa elérési útját.
4. Futtasd a teljes kódot. A hiányzó csomagokat a kód az elején telepíti (readr, ggplot2, car, lmtest, writexl, scales, readxl, rstudioapi).

A kód az eredménytáblákat az `eredmenyek`, az ábrákat az `abrak` mappába menti, ezeket magától létrehozza. R 4.3.3 verzióval ellenőrizve.

## Adatforrások

- StatsBomb nyílt adatok, https://github.com/statsbomb/open-data
- MLSZ Adatbank, https://adatbank.mlsz.hu/ (letöltés 2026. október 28.)
- Az MLSZ Játékvezetői Bizottságának adatai, A. Hanacsek, személyes közlés, 2026. október 31. és november 13.
- A VAR költsége, J. Zelei, személyes közlés, 2026. november 24.

## GMI-használat

A generatív MI (Claude, Anthropic) használatát a dolgozat végén található táblázat részletezi (G1-G5). A kódban a 4.3 és a 4.4 szakasz fejléce is jelzi.
