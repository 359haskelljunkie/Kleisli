# Kleisli <@)))><

Малка автономна екосистема, изследваща Haskell, теорията на категориите и изкуствения живот.

## Компилация с Cabal

```powershell
cabal build
cabal run kleisli
```

За Брайлова визуализация:

```powershell
cabal run kleisli -- --braille
```

## Компилация директно с GHC

От корена на проекта:

```powershell
ghc -O2 -isrc app/Main.hs -o kleisli
.\kleisli.exe
.\kleisli.exe --braille
```

## Структура

- `Kleisli.Types` — основните типове, състояния, генераторът на случайност и параметрите.
- `Kleisli.Geometry` — вектори, геометрия, движение и физика на тялото.
- `Kleisli.Brain` — планове, оценки, памет и автономни решения.
- `Kleisli.Ecosystem` — риби, растения, храна, размножаване и общият цикъл на света.
- `Kleisli.Rendering` — ASCII и Braille визуализацията и статусният ред.
- `Kleisli.Terminal` — въвеждащият екран, терминалният цикъл и стартирането.
- `app/Main.hs` — минимална входна точка на приложението.
