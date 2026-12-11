# Cyfrowy chaos w plikach – Projekt „JA”

Interaktywny dashboard stworzony w **R (Shiny)**, który analizuje i porównuje nawyki związane z organizacją plików na dyskach czworga członków zespołu.

## Cel projektu
Sprawdzenie, jak bardzo różnimy się w zarządzaniu cyfrowym bałaganem:
- Kto trzyma wszystko „luzem” w folderze **Pobrane (Downloads)** lub na **Pulpicie (Desktop)**, a kto skrupulatnie sortuje dokumenty w **Dokumentach (Documents)** i głębokich podfolderach?
- Kto ma najwięcej duplikatów (`kopia`, `(1)`), zrzutów ekranu i plików o nazwach typu `final_ostateczny_poprawiony`?
- Jak wygląda rozkład typów plików, ich rozmiaru oraz aktywności w czasie u każdej osoby?

## Źródło i struktura danych
Dane zostały zebrane przez każdego członka zespołu za pomocą zanonimizowanego skryptu w języku Python (skanującego foldery `Downloads`, `Desktop` oraz `Documents` z pominięciem plików systemowych i programistycznych). Skrypt **nie zapisuje nazw plików**, a jedynie ich metadane:
- `osoba`, `system` (`nt` – Windows, `posix` – macOS)
- `folder_glowny`, `glebokosc_folderu`
- `rozszerzenie`, `rozmiar_mb`
- `utworzono`, `zmodyfikowano`, `ostatni_dostep`
- `dlugosc_nazwy`
- flagi zanonimizowane: `czy_duplikat`, `czy_final`, `czy_screenshot`

## Technologie
- **Zbiór danych:** Python (`os`, `pathlib`, `pandas`)
- **Aplikacja i wizualizacje:** R, Shiny (`shiny`, `ggplot2`, `plotly`, `dplyr`)

## Planowane wizualizacje i porównania
Aplikacja w **Shiny** będzie skupiać się na porównaniu nawyków czworga członków zespołu w 5 głównych obszarach:

1. **Mapa „bałaganu” – gdzie lądują pliki?** *(wykres słupkowy skumulowany 100% / zgrupowany)*
   - Porównanie udziału plików w `Downloads`, `Desktop` i `Documents` dla każdej osoby.
   - Przełącznik między **liczbą plików** a **zajmowanym miejscem (`rozmiar_mb`)**.

2. **Głębokość struktury folderów** *(wykres pudełkowy / histogram)*
   - Rozkład zmiennej `glebokosc_folderu` pokazujący, kto wrzuca pliki „luzem” (głębokość `0`), a kto buduje rozbudowane drzewa podfolderów.
   - Możliwość filtrowania po wybranym folderze głównym.

3. **Indeks cyfrowego chaosu** *(wykres radarowy / słupkowy zgrupowany)*
   - Porównanie odsetka plików z flagami `czy_duplikat` (`kopia`, `(1)`), `czy_final` (`final`, `ostateczny`, `popraw`) oraz `czy_screenshot` u każdego członka zespołu.

4. **„Cmentarzysko” plików w czasie** *(wykres punktowy / liniowy)*
   - Zestawienie daty utworzenia (`utworzono`) z datą ostatniego dostępu (`ostatni_dostep`) oraz aktywność zapisywania plików w czasie.
   - Wskazanie udziału i rozmiaru („martwych”) plików, do których nikt nie zaglądał od dawna.

5. **Najpopularniejsze typy plików (TOP rozszerzenia)** *(treemap / poziomy wykres słupkowy)*
   - Zestawienie najczęstszych rozszerzeń (`.pdf`, `.docx`, `.jpg`, `.zip`, `.R` itd.) z możliwością porównania wybranych osób pod kątem liczby plików lub zajmowanej pamięci.

## Zespół
- Alekandra Rutkowska
- Oliwia Pernak
- Stanisław Zbrzeżny
- Matylda Szmigielska
