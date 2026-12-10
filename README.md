
# Kleisli <@)))><

<img width="1869" height="748" alt="{CB1C6C6F-3042-4D26-8A79-221E2C473454}" src="https://github.com/user-attachments/assets/1b02f984-7e1b-4d59-92c0-ba82bae64251" />


Малка автономна екосистема, изследваща Haskell, теорията на категориите и изкуствения живот.

<img width="1800" height="949" alt="733397052-a58a4bcb-8fa4-4994-92d6-620266c13021" src="https://github.com/user-attachments/assets/eefbf417-027d-4584-80f9-ac176c7e4324" />

## Компилация с Cabal

```powershell
cabal build
cabal run kleisli
```

За Брайлова визуализация:

```powershell
cabal run kleisli -- --braille
```

## Модел на поведението

Моделът може да бъде разглеждан като Mealy-подобна коалгебра за функтора:

\[
F(X)=A\rightarrow T(B\times X)
\]

Тук:

- \(A\) представя входа или възприятието.
- \(T\) представя контекста на изчислението.
- \(B\) е произведеното решение.
- \(X\) е следващото състояние на поведенческата машина.

Така паметта и поведението са част от една изрично моделирана структура.

<img width="1152" height="864" alt="Gemini_Generated_Image_fwnwksfwnwksfwnw" src="https://github.com/user-attachments/assets/e18b2f33-24b5-4c48-8408-c1386d5fcd2d" />

## 3. Промени и разширения от 8 декември 2026 г.

Днешната работа беше насочена към превръщането на аквариума от среда с риби и хранителни обекти в по-богата екосистема, в която организмите зависят и от състоянието на растителността.

### 3.1. Динамична растителност

Добавен беше нов тип организъм  `Plant`.

```haskell
data Plant = Plant
  { plantX      :: !Double
  , plantHeight :: !Double
  , plantHealth :: !Double
  , plantAge    :: !Double
  } deriving (Eq, Show)
```

## Компилация директно с GHC

От корена на проекта:

```powershell
ghc -O2 -isrc app/Main.hs -o kleisli
.\kleisli.exe
.\kleisli.exe --braille
```

## Структура

- `Kleisli.Types` - основните типове, състояния, генераторът на случайност и параметрите.
- `Kleisli.Geometry` - вектори, геометрия, движение и физика на тялото.
- `Kleisli.Brain` - планове, оценки, памет и автономни решения.
- `Kleisli.Ecosystem` - риби, растения, храна, размножаване и общият цикъл на света.
- `Kleisli.Rendering` - ASCII и Braille визуализацията и статусният ред.
- `Kleisli.Terminal` - въвеждащият екран, терминалният цикъл и стартирането.
- `app/Main.hs` - минимална входна точка на приложението.
