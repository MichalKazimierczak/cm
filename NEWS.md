# CleanMatch 1.4.1

## Documentation

* New workflow guide, `vignette("CleanMatch")`: the whole pipeline from `norma()` to `match_quality()` on a small
  example, the settings to choose at each step, work with large data, and a checklist of common problems.
* The quality classes have descriptive names: A details agree, B strong name only, C uncertain, D details disagree
  (before: confirmed, plausible, uncertain, conflicting). The classes themselves are unchanged.
* README: installation of the current version and a pointer to the guide.

# CleanMatch 1.4.0

## Changes to `match_quality()`

* New argument `candidates_side` (default `"a"`): whose candidates make a pair uncertain. With `"a"`, several B
  entities for one A entity (several Orbis ids for one IP person) count; several A entities for one B entity (the
  same applicant recorded twice) do not. "Close call", "not the best candidate" and `q_margin` then compare the
  candidates of the A entity only, "name shared in B" stays a weak signal and "name shared in A" no longer is.
  `q_candidates_b`, `q_key_freq_a` and `one_to_one` are still reported. `candidates_side = "both"` gives the 1.3.0
  results exactly.
* This changes results: pairs whose Orbis entity is matched to several IP records, and names shared within the IP
  data, no longer make a pair C on their own.
* Run the check on all ranked pairs, before keeping the best one of each entity: otherwise every entity has one
  candidate left and close calls cannot be seen.
* No more warnings when `pairs` has no rows.

# CleanMatch 1.3.0

## Changes to `match_quality()`

* Two new risk flags, meant to warn rather than to classify: a company named after a person is as easy to
  confuse as the person.
  - `q_person_like`: the entity is of type person, or its name contains a word that is a first name at least
    half of the time in the `first_names` table (`person_like_share`), also when the name has company words.
  - Distinctiveness on the reference side (`reference`, default the B side, for example Orbis):
    `q_rarest_word` is the number of reference names containing the name's rarest word, and `q_namesakes` the
    number of reference names expected to contain all its words by chance. At 1 or more (`namesakes_max`) the
    name is "not distinctive". It needs the stored `norma()` output of that side.
* A match on the name alone with a person-like or non-distinctive name is class C. This changes results:
  person names matched on the name alone were B when their name was not shared within the datasets.
  The reason "name frequency not available" is no longer given.
* Much faster on large data, with the same values in the existing columns: 200,000 pairs against a reference
  of 300,000 names take about 35 seconds (1.2.0: about 2 minutes).

## Other changes

* `build_first_names()` and `guess_person()` accept one country code for all names.

# CleanMatch 1.2.0

## New functions

* `build_first_names()` builds a table of first names from data with a separate first-name field, such as natural
  persons in the EUIPO register: per country and over all countries, how many persons have each word in their
  first name and how often it occurs in organisation names. Names common in company names (MARK, ROSE) get a low
  person share and do not count. The table is built from personal data: keep it with your data, it is not part
  of the package.

* `guess_person()` recognises names of natural persons with that table: after the comma for "SURNAME, FIRSTNAME"
  (as in PATSTAT), otherwise at the first and last word, for the name's country when it has enough data,
  otherwise for all countries. Legal forms and company words make an organisation.

## Changes to `match_quality()`

* New argument `first_names`: where the type columns give no type and the name has no legal form, the type is
  taken from a first name (`q_type_source` "first name") before falling back to the rule.
* New argument `type_side`: `"a"` or `"b"` lets one side decide the type of the pair, for example the IP side
  (EUIPO, PATSTAT) when the other side is Orbis. The default `"both"` works as in 1.1.0.
* New arguments `country_a` and `country_b` for looking first names up per country.

Results of the matching functions and the default results of `match_quality()` are unchanged.

# CleanMatch 1.1.0

## New functions

* `match_quality()` flags the quality of matched pairs, so that users can decide which matches to keep. It
  removes and changes nothing: it adds columns starting with `q_` to the output of `clean()` or `rankmatch()`:
  the evidence present on both sides and how much of it agrees (legal form, region, city, street), conflicts
  (legal forms, regions, cities), how similar the original names are (with words sorted, so a surname first
  equals a surname last), candidates per entity with the score margin to the next one, the entity type (from
  the EUIPO applicant type and PATSTAT `psn_sector` where given, otherwise guessed), and a class with its reasons
  in words: A confirmed, B plausible (name only, a name that is not weak), C uncertain, D conflicting.
  The stored output of `norma()` for each dataset is optional; with it, the function also counts how many
  entities share a name and recognises matches through part of a name ('trading as', 'h.o.d.n.').

* `quality_summary()` counts the pairs per class for organisations, persons and mixed pairs, and how often each
  reason occurs per class.

The matching functions are unchanged; results are the same as in 1.0.1.

# CleanMatch 1.0.1

## Bug fixes

* `clean()` works when no pair is one-to-one, for example a chunk of data in which every B entity is matched
  to several A entities: it stopped with "replacement has 1 row, data has 0" (also in 0.1.0). It also works
  on an empty table, and so does `rankmatch()`.

* `clean()` works when a column name is not a syntactic R name, for example `street a`: it stopped with
  "names do not match previous names" (0.1.0: "undefined columns selected").

# CleanMatch 1.0.0

## Licence

* CleanMatch is licensed under the European Union Public Licence, version 1.2 or later (`LICENSE.md`).

## Changes that affect results

* `harmonize_cities()` and `detect_address()` now match 91 historical German city names that end in
  a note in `cities`, such as `WIRZIBURG [A ]` for Wuerzburg (probably "[a. 704]" with the date
  removed). 0.1.0 read the note as a regex class and matched only "WIRZIBURG A". The note is now
  dropped, and the one phonetic transcription marked `[IPA]` (Liebenau) is no longer used.

* `norma_legal()`, and so `norma()`, no longer drops rows from countries without a list of legal forms
  (for example US, CN or JP) or without a country. They are kept, after the other rows, with an empty
  legal form. 0.1.0 removed them without a warning.

* `norma_legal()`, and so `norma()`, removes every weak word of a rule, not only the first one in the
  name: `DIE DELTA HOLDING GMBH` now gives `DELTA` (0.1.0: `DELTA HOLDING`), and `MUELLER BAECKEREI`
  gives `MULLER BACKEREI` (0.1.0: `MULLER BAECKEREI`). Names of the same company from two sources now
  normalise alike more often. This includes the rule for umlauts written as `UE`, `AE`, `OE` (see the
  next entries), which 0.1.0 applied only to the first occurrence in a name.

* `norma()` and `norma_trans()` transliterate only names that contain Greek or Cyrillic letters. The
  test for "Greek or Cyrillic" (`[Α-ΩA-Я]`) began with a Latin `A`, so it covered every Latin capital and
  sent nearly every BG, CY and GR name through transliteration: `Maya Khristov Trading OOD` became
  `MAA HRISTOV TRADING`, now `MAYA KHRISTOV TRADING`.

* `harmonize_cities()`, `detect_address()` and `norma()` keep exactly the letters of the Latin, Greek and
  Cyrillic alphabets (`\\p{Latin}`, `\\p{Greek}`, `\\p{Cyrillic}`) and turn everything else into spaces.
  The old ranges (`a-я`, `A-Я`) also began with Latin letters: they kept symbols such as `°` and `©`, and
  dropped Cyrillic letters outside `а-я`, such as `ё`, `і` and `ј`, which the city list contains. For
  example `пфаффенгофен ан дер ільм` matched the wrong city (PFAFFENHOFEN), now PFAFFENHOFEN AN DER ILM.
  The R code is now pure ASCII.

* `nmatch()` leaves out rows with a missing or empty name. With `sort = TRUE` (the default) a missing
  name got the empty key and was paired with every empty name in the other dataset, which could create
  many false pairs. Matched pairs between real names are unchanged; their order within a key can differ.

* `harmonize_cities()` names the new columns `<city_a>_harmonized` and `<city_b>_harmonized` in all
  cases. It picked every column whose name appears inside `city_a`, so with columns `city` and
  `city_orbis` both new columns were called `city_harmonized` (one result could no longer be reached by
  name), and an extra column `a` gave `a_harmonized`.

* `clean()` uses the region from dataset A (`orb_reg`) whenever the postal code of A gives no region,
  also when the postal code is missing. Before, only codes not found in the list fell back to `orb_reg`;
  a missing code left `reg_a` as `NA` and `reg_sim` as `FALSE`, lowering the score of true matches in
  `rankmatch()`.

* The Greek weak words in `weak_words_regex` are removed only as whole words. Six rules had no word
  boundaries and one began with `\H` instead of `\b`, so they cut parts out of longer words:
  `ATHINAIKI ZYTHOPOIIA` gave `IKI ZYTHOPOIIA` (now `ZYTHOPOIIA`), `GREEKFOOD` gave `FOOD`, `ANELLADA`
  gave `A`. The change is made by `data-raw/weak_words_gr_boundaries.R`.

* The weak-word rule that turns `UE`, `AE` and `OE` into `U`, `A` and `O` (so that `MUELLER`, `MÜLLER`
  and `MULLER` all give `MULLER`) now applies in the German-speaking countries DE, AT, CH and LI. It is
  new for CH and LI, and removed for BG, where Latin-script names have no umlaut spellings and it only
  shortened them (`BOEV` gave `BOV`). LU is left out because its rules are also used for BX (Benelux),
  where Dutch names would be changed (`HOEK` would give `HOK`). The change is made by
  `data-raw/weak_words_umlaut_countries.R`.

* The umlaut rule no longer shortens the most common German words and names where `UE`, `AE`, `OE`
  are not umlauts. `UE` stays after `A`, `E` and `Q` (`BAUER`, `NEUE`, `FEUER`, `STEUER`, `QUELLE`) and in a
  final `-UEL` (`SAMUEL`, `MANUEL`); `AE` stays in a final `-AEL` (`MICHAEL`, `ISRAEL`, `RAFAEL`). Umlauts
  written as `UE`, `AE`, `OE` still match umlauts already removed (`MUELLER`, `MÜLLER` and `MULLER` all give
  `MULLER`; `GUENTHER` gives `GUNTHER`; `MINERALOEL` gives `MINERALOL`). Rare cases such as `POET`,
  `BLUE` or `MICHAELA` are still shortened. The change is made by `data-raw/weak_words_umlaut_exceptions.R`.

* `detect_region()` gives no region (`""`, or `NA` for a missing code) for a country without postal codes
  in `zip_codes`, such as CH or GB, instead of stopping. `clean()` therefore works for these countries
  and uses the region from dataset A (`orb_reg`); before, it stopped with an error.

* `detect_region()` gives each region once per value. `80331 80333` (two codes in DE212) gave
  `DE212, DE212`, now `DE212`; in Cyprus, where many codes are listed twice, `CY000, CY000` is now `CY000`.

* `detect_region()` finds Dutch postal codes written without the space or in lower case (`1012AB`,
  `1012ab`), which the list stores as `1012 AB`. `1012ABC` still gives no region.

* `cities` is rebuilt from a fresh GeoNames download (`cities1000.zip`, 23 October 2026) by
  `data-raw/cities.R`, which documents every step. It now covers the 27 EU countries and the United Kingdom
  (61,576 places): Greece (`GR`) and the United Kingdom (`GB`) are new, so `harmonize_cities()` and
  `detect_address()` work for them; they stopped with an error before. Other changes:
  - Alternate names that GeoNames transliterated automatically from other scripts (`lu sen bao cheng`,
    `wa te lin gen`) are left out; they gave junk patterns such as `TI` or `WL Z` that matched short words
    in any address.
  - Cyrillic names keep all their letters (the old list had lost `і`, `ї`, `є`: `Н ДЕРАНВЕН`).
  - When places share a name, the one with the largest population wins (before, whichever row came first).
  - Some official names now follow GeoNames' current spelling, often the English form: `PADOVA` is now
    `PADUA`, `NUERNBERG` is `NUREMBERG`, `ANTWERPEN` is `ANTWERP`.
  Of 144,041 names in both the old and the new list, 0.66% now give a different city, mostly because of these
  new official names. The list has two new columns, `geonameid` and `population`.

* `clean()` handles data with several countries: each postal code is looked up in the list of its row's
  country. Before, all codes were looked up with every country code at once, which mixed the lists up.

* `detect_address()` keeps the words around a removed city apart: `UL LESNA 50 PLOTY` gave the street
  `UL50` after removing a city between `UL` and `50`, now `UL 50`. Extra spaces in the street are removed.

* `norma_short()`, and so `norma()`, recognises five 'trading as' phrases that never matched: `OPERANDO
  COMO`, `WITH DISTINCTIVE TITLE`, `IN ABBREVIATO`, `H O D N` (Dutch "handelende onder de naam") and
  `HODN`. Line breaks inside the pattern and backspace characters (`"\bHODN\b"` in a normal R string) had disabled them; the
  phrases are now a list. `H O D N` and `HODN` match only as whole words, so Polish names such as
  `ZACHODNI` or `WSCHODNIA` are not split.

* `norma_short()` splits a name at every phrase: `A TRADING AS B TRADING AS C` gives `A`, `B` and `C`
  (0.1.0: `A TRADING AS B` and `C`). The parts no longer keep a trailing space.

* `norma_legal()` recognises the German-language legal forms of Liechtenstein: `AG` and `AKTIENGESELLSCHAFT`
  (AG), `STIFTUNG` (FOUNDATION, as for CH), `ANSTALT` and `TRUST REG` / `TREUUNTERNEHMEN`. The LI list had only
  the French forms, so `MUELLER AG` kept `AG` in the name. The change is made by `data-raw/legal_forms_li.R`.

* `clean()` has a new argument `p`, the prefix weight of the Jaro-Winkler similarity used for names, legal
  forms, cities and streets. The default `p = 0` gives the Jaro similarity, as before (the code said
  "jw" and a comment said Levenshtein, but the result was Jaro); `p = 0.1` gives the usual Jaro-Winkler
  similarity.

* `detect_address()` chooses the city by its position: the place that follows the postal code most closely
  (or the one just before the code, as in `London SW1A 2AA`); without a postal code, a place directly after a
  street word (`UL`, `RUE`, `VIA` and others) comes last. Street and district names that are also place names
  were taken as the city: `ul. Lesna 50, 31-123 Ploty` gave LESNA, now PLOTY; `80331 Muenchen Altstadt` gave
  ALTSTADT, now MUNICH. In the test addresses, 42 of 150 cities change, all to the right town. Without a
  postal code a district after the city can still win.

* `detect_address()` no longer takes the last letter of the word before the postal code as a country letter
  (`London SW1A 2AA` gave `LONDO` and the code `W1A 2AA`; `Berlin 10117` gave `BERLI`). `Cedex` is removed in
  any case, with its number (`Paris Cedex 01`); before, only `CEDEX` in capitals was.

## Bug fixes

* Country codes may be written as Eurostat writes them: `EL` for Greece and `UK` for the United Kingdom
  are read as `GR` and `GB`, the ISO codes of the package data, and lower case is accepted (`de`). This
  applies to `harmonize_cities()`, `detect_address()`, `detect_region()` (and so `clean()`), and to the
  legal forms and transliteration in `norma()`, `norma_legal()` and `norma_trans()`. Before, `EL` and
  `UK` found no cities, regions or legal forms. The country column itself is not changed.

* All functions that take a table accept tibbles and data.tables as well as data frames; they return a data
  frame. `harmonize_cities()`, `nmatch()`, `norma_short()`, `norma_legal()` and `norma_trans()` failed or gave
  wrong results with them. Column names that are not syntactic R names (`city (old)`) are kept as they are.

* `rankmatch()` works without a `bvd_is_root` column (an Orbis field no CleanMatch function creates): the term
  is left out of the score, `prefer_root` has no effect, and a message says so. Before, the score could not
  be computed.

* `clean()` works when the key columns are literally named `key_a` or `key_b`; it stopped with
  "invalid first argument".

* `detect_address()` no longer overwrites and deletes columns of yours named `city` or `miasto`, which it
  used for its own intermediate results.

* `harmonize_cities()`, `detect_address()`, `detect_region()`, `norma_legal()` (and so `norma()` and
  `clean()`) no longer create or overwrite objects in your global environment. They called `data()`,
  which loads into the global environment, so an object of yours named `cities`, `zips`, `pc`, `l` or `w`
  was replaced by the package data. They now read the data with `CleanMatch::cities` and so on.
  `data(zip_codes)` and the other `data()` calls still work as before when you use them yourself.

## Packaging

* Every exported function has an example that runs (`example(clean)` and so on); the old examples used objects
  that did not exist. `norma_short()` returns its result visibly.

* `detect_address()` and `detect_region()` are exported and documented: they can be used on their own
  (`clean()` uses `detect_region()`).

* `DESCRIPTION` lists every package the code uses (`stringdist`, `plyr` and `utils` added; `dplyr` removed,
  it was not used). The package no longer imports whole packages, so loading it no longer warns about
  "replacing previous import" (`first`, `last`, `between`, `extract`).

## Performance

These changes on their own keep the output of 0.1.0; the tests in `tests/testthat/` checked it when they were
made, before the changes above.

* `harmonize_cities()` looks city names up in a table instead of running one regex per city of the
  country over all rows (41,031 for DE). It also cleans each distinct name once. About 100 times
  faster on 1,000 rows; 1 million rows of DE take seconds instead of an estimated 12 hours.

* `detect_address()` uses the same lookup as `harmonize_cities()` to find the city in each distinct
  address, then removes it once. About 100 times faster on 500 PL addresses.

* `detect_region()` looks up the pieces of each distinct value that are as long as a postal code,
  instead of testing every postal code of the country (462,780 for NL) on every value. 45 to 100
  times faster; 1 million NL codes take about 5 seconds. `clean()` calls it once for both zip columns.
  For a country with no postal codes it now stops with a clear message; 0.1.0 also stopped, with an
  unclear one (or, for a single value, returned `character(0)`).

* `norma_short()` splits only the names that contain a 'trading as' phrase. `ifelse()` ran the
  slow `(.*)phrase(.*)` replacement on every name. About 50 times faster; `norma()` on 20,000
  names went from 23 to 3.4 seconds.

* `norma_legal()` detects each legal-form pattern once instead of twice and replaces it only in
  the names where it was found; the weak-words step no longer runs `str_detect()`. About 2 times faster.

* `nmatch()` builds the matching key in one pass over the distinct names. About 5 times faster.
  It no longer fails when every name in `b` has the same number of words (0.1.0 stopped with
  "replacement has n rows").

# CleanMatch 0.1.0

* First version.
