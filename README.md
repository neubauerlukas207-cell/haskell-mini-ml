# Mini-ML

[![CI](https://github.com/neubauerlukas207-cell/haskell-mini-ml/actions/workflows/ci.yml/badge.svg)](https://github.com/neubauerlukas207-cell/haskell-mini-ml/actions/workflows/ci.yml)

Malý funkcionální jazyk ve stylu ML napsaný v Haskellu. Má **inferenci typů Hindley–Milner** (algoritmus W s unifikací, occurs checkem a let-polymorfismem), seznamy, dvojice a pattern matching, vyhodnocovač call-by-value a REPL. Programy nepotřebují jedinou typovou anotaci.

```
$ mini-ml
Mini-ML  (:help for commands, :quit to exit)
ml> :type map
map : ('a -> 'b) -> 'a list -> 'b list
ml> let rec fix f x = f (fix f) x
val fix : (('a -> 'b) -> 'a -> 'b) -> 'a -> 'b = <fun>
ml> let compose f g x = f (g x)
val compose : ('a -> 'b) -> ('c -> 'a) -> 'c -> 'b = <fun>
ml> let id x = x in (id 1, id [true])
- : int * bool list = (1, [true])
ml> filter (fun x -> x mod 3 == 0) (range 1 20)
- : int list = [3; 6; 9; 12; 15; 18]
ml> fun x -> x x
<repl>:1:10: type error: occurs check: cannot construct the infinite type 'a = 'a -> 'b
  |
1 | fun x -> x x
  |          ^
```

Chyby mají vždy soubor, řádek a sloupec a ukazují místo ve zdrojáku:

```
$ mini-ml examples/type-error.ml
examples/type-error.ml:5:20: type error: expected int, but got bool
  |
5 | length [1; 2; 3] + true;;
  |                    ^
```

## Jazyk

```ocaml
let rec qsort xs = match xs with
  | [] -> []
  | pivot :: rest ->
      qsort (filter (fun x -> x < pivot) rest)
      @ [pivot]
      @ qsort (filter (fun x -> x >= pivot) rest)
;;

qsort [5; 3; 8; 1; 9; 2; 7];;                        (* [1; 2; 3; 5; 7; 8; 9] *)
let id x = x in (id 42, id true);;                   (* (42, true) *)
fix (fun self n -> if n < 2 then n else self (n - 1) + self (n - 2)) 20;;   (* 6765 *)
```

- **Hodnoty:** celá čísla s libovolnou přesností, `true`/`false`, seznamy `[1; 2; 3]`, dvojice `(a, b)`, funkce.
- **Výrazy:** `let`, `let rec`, `fun x y -> …`, `if … then … else …`, `match … with | p -> e | …`, aplikace `f x y`.
- **Operátory** (od nejnižší priority): `||`, `&&`, `== <> < <= > >=`, `::` `@`, `+ -`, `* / mod`, unární `-`.
- **Vzory:** `_`, proměnná, číselný a logický literál, `[]`, `x :: xs`, `[a; b]`, `(a, b)` – libovolně vnořené.
- **Program** je posloupnost deklarací `let …` a výrazů; výraz, který následuje po deklaraci, se odděluje `;;` (jako v OCamlu). Komentáře `(* … *)` mohou být vnořené.
- **Standardní knihovna** je napsaná přímo v Mini-ML ([`Stdlib.hs`](src/MiniML/Stdlib.hs)) a při startu se typově kontroluje stejně jako uživatelský kód: `map filter foldl foldr length sum reverse range sort zip take drop concat exists for_all mem fst snd compose flip fix …`

## Jak to funguje

```
zdrojový text ──► Parser ──► AST s pozicemi ──► Infer (algoritmus W) ──► Eval ──► hodnoty
               megaparsec                         │                     call-by-value,
                                                  ▼                     uzávěry
                                          typová schémata
                                       ∀a b. (a -> b) -> a list -> b list
```

| Modul | Co dělá |
|---|---|
| [`Parser.hs`](src/MiniML/Parser.hs) | megaparsec, tabulka operátorů (`makeExprParser`), cukr pro `let f x = …` a `[a; b]`, chyby s pozicí |
| [`Infer.hs`](src/MiniML/Infer.hs) | algoritmus W: substituce, unifikace s occurs checkem, generalizace u `let`, instanciace u proměnných, kontrola vzorů |
| [`Types.hs`](src/MiniML/Types.hs) | typy a schémata, výpis s proměnnými `'a 'b …` pojmenovanými podle pořadí výskytu |
| [`Eval.hs`](src/MiniML/Eval.hs) | vyhodnocení v prostředí s uzávěry; `let rec` „zaváže uzel“ díky línosti Haskellu |
| [`Pretty.hs`](src/MiniML/Pretty.hs) | výpis AST zpět do zdrojového kódu s minimem závorek |
| [`Interpreter.hs`](src/MiniML/Interpreter.hs) | propojení fází, sezení REPL, formátování chyb s výřezem zdroje |

Pár detailů:

- **Let-polymorfismus:** `let id = fun x -> x in (id 1, id true)` projde, ale `fun id -> (id 1, id true)` ne – proměnná z lambdy se nezobecňuje. Zobecňují se jen typové proměnné, které nejsou volné v prostředí, takže `fun x -> let y = x in (y 1, y true)` je správně odmítnuto.
- **Chybové hlášky** ukazují na konkrétní podvýraz: u aplikace na argument, u `if` na podmínku nebo druhou větev, u operátoru na operand.
- **Rovnost** `==` je polymorfní (`'a -> 'a -> bool`); porovnání dvou funkcí je běhová chyba, stejně jako v OCamlu.
- **Běhové chyby** jsou jen tři „legitimní“: dělení nulou, nesedící `match` a porovnání funkcí. Čtvrtý druh, *zaseknutí* (např. aplikace čísla), u dobře typovaného programu nesmí nastat – a to hlídají property testy.

## Testy

Testy používají **hspec** a **QuickCheck** a běží v CI pro GHC 9.6 a 9.8:

- **Inference typů** – odvozené typy `map`, `compose`, `fix`, `foldl`, `foldr`, `flip`, `zip`, S-kombinátoru; let-polymorfismus a jeho hranice; typové chyby (occurs check přes funkci i seznam, nesoulad typů, nefunkce v aplikaci, neznámá proměnná, duplicitní proměnná ve vzoru) včetně přesného textu a pozice.
- **Vyhodnocení** – priorita a asociativita, zkracování `&&`/`||`, call-by-value, lexikální rozsah uzávěrů, hluboká rekurze, velká čísla, vnořené vzory, běhové chyby s pozicí.
- **Parser** – priorita operátorů, neasociativní porovnání, cukr, komentáře, pozice chyb.
- **Property testy:**
  - *bezpečnost typového systému:* generátor řízený typem staví dobře typované výrazy; žádný se při vyhodnocení nezasekne a výsledná hodnota má očekávaný typ (progress + preservation),
  - totéž pro **náhodné netypované výrazy**: co typová kontrola přijme, se nezasekne (zbytek odmítne),
  - odvozený typ je vždy alespoň tak obecný jako typ, pro který byl výraz vygenerován,
  - `parse (pretty e) == e` pro vygenerované výrazy,
  - standardní knihovna (`sort`, `reverse`, `length`, `sum`, `map`, `filter`) dává stejné výsledky jako Haskell.

Že testy něco hlídají, jsem ověřil schválně zanesenými chybami (vynechaný occurs check, generalizace bez ohledu na prostředí, neunifikované větve `if`) – pokaždé selhaly.

## Spuštění

Potřeba je GHC 9.6+ a cabal (např. přes [ghcup](https://www.haskell.org/ghcup/)).

```bash
cabal build
cabal run mini-ml                              # REPL (:type, :env, :help, :quit)
cabal run mini-ml -- examples/demo.ml          # spustí program, vypíše hodnoty výrazů
cabal run mini-ml -- check examples/demo.ml    # jen typová kontrola, vypíše typ každé položky
cabal test                                     # testy
```

## Omezení a další kroky

Jazyk nemá vlastní datové typy (jen seznamy a dvojice), řetězce ani vzájemnou rekurzi (`let rec … and …`); `match` nekontroluje úplnost větví, takže neúplný vzor skončí běhovou chybou. Rekurze v `let rec` je monomorfní. Přirozené další kroky jsou algebraické datové typy s kontrolou úplnosti vzorů, typové třídy pro rovnost (místo běhové chyby u funkcí) a kompilace do bytecode místo stromového interpretu.
