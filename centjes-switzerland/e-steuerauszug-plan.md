# Plan: produce an uploadable eCH-0196 E-Steuerauszug from `centjes-switzerland taxes`

## Purpose

The `taxes` command exists to automate filing Swiss taxes.
Everything it does that does not serve that is dead weight and should go.

Today it produces an eCH-0119 XML that cannot be submitted anywhere, which is
the bulk of the command's XML machinery.
This plan replaces it with an eCH-0196 E-Steuerauszug wrapped in an eCH-0270
barcode PDF, which ZHprivateTax does import, and deletes what the switch makes
unnecessary.

## Goal

`centjes-switzerland taxes` emits `e-steuerauszug.pdf` into the packet: a
human-readable statement page followed by eCH-0270 barcode sheets carrying an
eCH-0196 E-Steuerauszug.
That one file is uploaded in ZHprivateTax, which reads the XML out of the
barcodes and fills the Wertschriftenverzeichnis.

The Wertschriftenverzeichnis feeds two numbers on the main form, both named on
the ZH form itself:

* Ziffer 150, "4.1 Ertrag aus Wertschriften, Guthaben und Lotterien"
* Ziffer 400, the Steuerwert under section 30

Within the Wertschriftenverzeichnis, eCH-0119 names the same positions as
Ziffer 539 (Bruttoerträge A), 542 (Bruttoerträge B) and 540
(Verrechnungssteueranspruch).

## Orientation

Work happens on the `e-steuerauszug` branch, where this file lives.

### Where things are

Everything is in `centjes-switzerland/`.

| Path | What it is |
| --- | --- |
| `src/Centjes/Switzerland/Command/Taxes.hs` | the command; builds the packet |
| `src/Centjes/Switzerland/Report/Taxes.hs` | re-export surface |
| `src/Centjes/Switzerland/Report/Taxes/Types.hs` | `TaxesInput`, `TaxesReport`, and `parseTaxesInput` |
| `src/Centjes/Switzerland/Report/Taxes/ETax.hs` | the eCH-0119 XML, to be deleted |
| `src/Centjes/Switzerland/Report/Taxes/Typst.hs` | the typst `Input` that drives `README.pdf` |
| `src/Centjes/Switzerland/XML.hs` | `ToElement`, `ToNodes`, per-standard element helpers |
| `src/Centjes/Switzerland/Schema.hs` | embeds the XSD directory, `withEmbeddedSchemaDir` |
| `assets/taxes.typ` | the `README.pdf` template |
| `assets/schemas/catalog.xml` | hand-written xmllint catalog |
| `nix/schemas.nix` | hash-pinned XSD fetches |
| `test_resources/{empty,example}/` | the two golden scenarios |

`Report/VAT/EMWST.hs` is the worked example of exactly the pipeline being built
here: a report type, `ToElement` instances, `produceXMLReport`,
`xmlReportDocument`, `xmlRenderSettings`, then `Command/VAT.hs` writing it and
validating it with `xmllint` against the embedded schemas.
Copy its shape rather than inventing one.
It is also why `XML.hs`, `Schema.hs` and the eCH-0217 closure survive step 1.

### Build and test

```
nix develop
cabal build centjes-switzerland --ghc-options=-Werror
cabal test centjes-switzerland
cabal test centjes-switzerland --test-options "--golden-start"   # new goldens
cabal test centjes-switzerland --test-options "--golden-reset"   # changed goldens
nix flake check
```

Deleting or adding modules means regenerating the derived files, which the
pre-commit hooks do:

```
pre-commit run -a hpack        # centjes-switzerland.cabal
pre-commit run -a cabal2nix    # default.nix
pre-commit run -a ormolu
```

`nix flake check` runs `weeder-check`, which will fail on anything step 1
orphans. That is the signal the deletion is complete, not a nuisance.

### Adding zint

Two sites, and the nixpkgs attribute is `zint-qt`; plain `zint` throws
"has been renamed to/replaced by 'zint-qt'".

* `nix/overlay.nix`, the `wrapProgram ... --prefix PATH` list that currently
  names `final.typst` and `final.libxml2`
* `flake.nix`, the dev shell `buildInputs` that currently name `libxml2` and
  `typst`

### Re-reading the official documents

They are PDFs and the useful parts are tables, so extract with layout preserved:

```
nix run nixpkgs#poppler-utils -- pdftotext -layout doc.pdf doc.txt
```

The attribute is `poppler-utils`, not `poppler_utils`.
Note that ech.ch serves some documents over http only, and the schemas live on
`share.ech.ch` rather than `www.ech.ch`.

### Known-good reference statement

This validates against eCH-0196 2.2 with the catalog below.
It is the smallest thing that does, and it is a self-issued statement with no
clearing number, no UID and no signature.
Keep it as the shape to aim at, and as the first golden.

```xml
<?xml version="1.0" encoding="UTF-8"?>
<taxStatement xmlns="http://www.ech.ch/xmlns/eCH-0196/2"
              minorVersion="0"
              id="CH00000012025123101"
              creationDate="2026-01-15T10:00:00"
              taxPeriod="2025"
              periodFrom="2025-01-01"
              periodTo="2025-12-31"
              canton="ZH"
              totalTaxValue="12345.67"
              totalGrossRevenueA="12.34"
              totalGrossRevenueB="0"
              totalWithHoldingTaxClaim="4.32">
  <institution name="Centjes self-issued"/>
  <client clientNumber="1" firstName="Syd" lastName="Example"/>
  <listOfBankAccounts totalTaxValue="12345.67" totalGrossRevenueA="12.34"
                      totalGrossRevenueB="0" totalWithHoldingTaxClaim="4.32">
    <bankAccount bankAccountName="Neon CHF" bankAccountCountry="CH"
                 bankAccountCurrency="CHF" totalTaxValue="12345.67"
                 totalGrossRevenueA="12.34" totalGrossRevenueB="0"
                 totalWithHoldingTaxClaim="4.32">
      <taxValue referenceDate="2025-12-31" balanceCurrency="CHF"
                balance="12345.67" value="12345.67"/>
      <payment paymentDate="2025-12-31" amountCurrency="CHF" amount="12.34"
               grossRevenueA="12.34" grossRevenueB="0" withHoldingTaxClaim="4.32"/>
    </bankAccount>
  </listOfBankAccounts>
</taxStatement>
```

The catalog entries that resolve its imports, to be merged into
`assets/schemas/catalog.xml`:

```xml
<uri name="http://www.ech.ch/xmlns/eCH-0007/6/eCH-0007-6-0.xsd" uri="eCH-0007-6-0.xsd" />
<uri name="http://www.ech.ch/xmlns/eCH-0008/3/eCH-0008-3-0.xsd" uri="eCH-0008-3-0.xsd" />
<uri name="http://www.ech.ch/xmlns/eCH-0010/7/eCH-0010-7-0.xsd" uri="eCH-0010-7-0.xsd" />
<uri name="http://www.ech.ch/xmlns/eCH-0097/4/eCH-0097-4-0.xsd" uri="eCH-0097-4-0.xsd" />
```

The eCH-0007/6 and eCH-0008/3 lines already exist in the catalog under the
eCH-0217 dependency closure, so only the eCH-0010/7 and eCH-0097/4 lines are
new.

### Known-good barcode command

Produces exactly one 290x35 px segment at the eCH geometry.
`I` is the 1-based segment index, `C` the segment count, and the 12-digit ID is
the four `PDFMacroFileId` triplets.

```
zint --barcode=55 --binary --cols=13 --rows=35 --secure=4 \
     --structapp=I,C,899123456789 \
     --noquietzones --scale=0.5 --height=35 \
     --output=segment.png --input=chunk.bin
```

Swap `--output`/`--input` for `--dump` to get the 35-line hex matrix used for
golden tests.
Assert that it is exactly 35 lines: zint grows the symbol silently if a chunk is
too large.

## Why not just upload the eCH-0119 XML

There is no channel for it.
eCH-0119 defines only the XML structure and explicitly disclaims both transport
("Der Standard befasst sich nicht im Detail mit der Thematik der Übermittlung
der Daten, des Systemaufbaus und der technischen Umsetzung der Gesamtlösung")
and barcode generation ("Der Standard liefert keine Möglichkeit einen Barcode zu
erzeugen").
Its use-case diagram does include an upload from a declaration application to a
cantonal backend, but each canton builds that channel itself and Zurich
publishes none.
ZHprivateTax offers exactly two imports: prior-year takeover from the retired
Private Tax, and PDF Belege whose barcodes it reads.
VAT differs only because eCH-0217 goes to a federal ESTV portal that does accept
an XML upload.

The eCH-0119 "Barcode-Blatt" is real but is the paper route: print the
declaration plus barcode sheets, post it to the scan centre, which reconstructs
the XML (hence `source = 1 = 2D-Barcode-Scanning` in the eCH-0119 header).
No eCH standard publishes that sheet's layout, so it is a vendor convention and
the payoff is a posted envelope.
Not worth reverse-engineering.

This conclusion does not depend on the eCH-0196 experiment succeeding, so the
eCH-0119 machinery can be deleted before anything else is built.

## Official documentation

| Document | Purpose | Location |
| --- | --- | --- |
| eCH-0196 V2.2.0 E-Steuerauszug | the standard; field semantics and rounding rules | <http://www.ech.ch/sites/default/files/dosvers/hauptdokument/STAN_d_DEF_2022-06-07_eCH-0196_V2.2.0_E-Steuerauszug_.pdf> |
| eCH-0196 V2.2.0 Technische Wegleitung (Beilage 1) | process, XMLDSig, signature checking | <http://www.ech.ch/sites/default/files/dosvers/beilagen/BEIL1_d_DEF_2022-06-07_eCH-0196_V2.2.0_Technische%20Wegleitung.pdf> |
| eCH-0196 Barcode-Generierung (Beilage 2) | normative barcode parameters, root ID, CODE128C layout | <https://www.ech.ch/sites/default/files/dosvers/beilagen/BEIL2_d_DEF_2022-06-07_eCH-0196_V2.0.0_Barcode%20Generierung%20-%20Technische%20Wegleitung.pdf> |
| eCH-0270 V1.0.0 Barcode-Generierung | successor spec; sheet placement and margins | <https://www.ech.ch/sites/default/files/imce/eCH-Dossier/eCH-Dossier_PDF_Publikationen/Hauptdokument/STAN_d_DEF_2024-11-04_eCH-0270_V1.0.0_Barcode%20Generierung.pdf> |
| eCH-0196 2.2 XSD | the schema to validate against | <https://share.ech.ch/xmlns/eCH-0196/2.2/eCH-0196-2-2.xsd> |
| eCH-0119 V4.0.0 E-Tax Filing | the attribute-to-Ziffer mapping, which outlives the XML | <https://www.ech.ch/sites/default/files/dosvers/hauptdokument/STAN_d_DEF_2021-03-08_eCH-0119_V4.0.0_E-Tax%20Filing_1.pdf> |
| Wegleitung ZH 2025 | the canton's description of the import, and the Ziffern on the form | <https://www.zh.ch/content/dam/zhweb/bilder-dokumente/themen/steuern-finanzen/steuern/natuerlichepersonen/2025/est-wegleitungen-uj/305%20Wegleitung%20ZH%202025%20UJ%20bf%20DEF.pdf> |
| ZHprivateTax FAQ | what the portal accepts | <https://zhprivatetax.ch/app/uploads/2025/12/FAQs_ZHprivateTax-1.pdf> |
| ZH media release, January 2026 | confirms paper and third-party software remain | <https://www.zh.ch/de/news-uebersicht/medienmitteilungen/2026/01/digitale-steuererklaerung-kanton-zuerich-setzt-auf-den-online-kanal-zhprivatetax.html> |

The canton states the payoff itself in the Wegleitung:
"Sie können diesen eSteuerauszug in eine der Steuerdeklarationslösungen Online
oder Offline importieren und müssen sämtliche Angaben somit nicht mehr eingeben."

2.2.0 is the current version; 2.3, 2.4 and 3.0 are not published.

### Prior art worth reading before writing code

* <https://github.com/jvonscheidt/ibkr-etaxstatement> produces eCH-0196 plus an
  eCH-0270 barcode PDF from an Interactive Brokers export and reports it
  importing into ZHprivateTax.
  Its notes come from decoding real accepted statements; most usefully, it
  records that a single-codeword Macro file ID is rejected by ZHprivateTax.
* <https://github.com/zdavatz/taxtsueri> generates eCH-0119 for Zurich and
  independently concludes there is no open upload API for it.

## Established by experiment

Checked by running the tools, not read off a document.

* A self-issued statement validates against the XSD.
  `institutionType` requires only `name`; `uid` and `lei` are optional.
  No clearing number and no signature are needed to satisfy the schema.
* The schema closure is eCH-0007/6, eCH-0008/3, eCH-0010/7 and eCH-0097/4.
  eCH-0007-6-0 and eCH-0008-3-0 are already fetched for eCH-0217.
  Unlike eCH-0119 the imports carry `schemaLocation`, so no patch is needed.
* `zint` (nixpkgs `zint-qt`) covers both barcodes.
  `--barcode=55 --binary --cols=13 --rows=35 --secure=4 --structapp=I,C,ID
  --noquietzones --scale=0.5 --height=35` yields exactly the 290x35 px native
  image eCH-0270 section 2.2.3 asks for.
  A 12-digit `--structapp` ID is exactly the "4 Integer" `PDFMacroFileId`, and
  zint enforces the range itself: triplet values outside 000 to 899 are refused
  with "Error 744".
* zint treats `--rows=35` as a minimum and silently grows past it: 450 bytes of
  payload give 35 rows, 500 give 36, 560 give 40.
  Growing past 35 breaks the fixed six-segments-per-sheet layout, so chunk at
  450 bytes or less and assert that `--dump` returns exactly 35 lines.
* `zint --dump` is byte-for-byte deterministic across runs, so the barcode
  matrices can be golden-tested without decoding anything.
* No PDF417 decoder is packaged: nixpkgs `zxing-cpp` installs only the library
  with no `ZXingReader`, and `zbar` finds zero symbols in a PDF417 image.
  So do not plan a decode-based roundtrip test; the decode test is the
  ZHprivateTax import itself.
* zint cannot set `PDFMacroFileName`.
  Its man page documents `--structapp=I,C[,ID]` as index, count and shared
  identifier only, with no access to the optional Macro PDF417 fields.
* The whole chain works end to end: statement XML, zlib level 9 (payload starts
  `78 da`, not raw deflate), chunked, two segments, two 290x35 images.

### Schema hashes for `nix/schemas.nix`

```
eCH-0196-2-2.xsd   https://share.ech.ch/xmlns/eCH-0196/2.2/eCH-0196-2-2.xsd
                   sha256-HU+bids8RkZ3Jep3DluKrqb3ORgsK/A6mySgxgc6Zog=
eCH-0010-7-0.xsd   http://www.ech.ch/xmlns/eCH-0010/7/eCH-0010-7-0.xsd
                   sha256-yNPFs2uK+f+KPUka8NPoTodUmmHmLNKd2nlW5WPSCHI=
eCH-0097-4-0.xsd   http://www.ech.ch/xmlns/eCH-0097/4/eCH-0097-4-0.xsd
                   sha256-+92+4Dp5FJmW7I3/KgO0sqic9dDpyTuf2+Gc8St8Jl4=
```

### Barcode parameters

From eCH-0270 section 2.2 and eCH-0196 Beilage 2 section 2.2.

| Parameter | Value |
| --- | --- |
| Symbology | PDF417 Structured Append, ISO/IEC 24728 |
| Compression | ZLIB, best compression, over the XML |
| Geometry | 13 columns, 35 rows, EC level 4, 6 segments per A4 sheet |
| Native image | 290x35 px; element 0.04 to 0.042 cm wide, 0.08 cm high |
| Placed size | 12.18 cm by 2.8 cm |
| Last segment | padded to 35 rows |
| Macro fields | `PDFMacroFileName` is the document ID, `PDFMacroFileId` is 4 integers each 0 to 899 |
| Sheets | landscape, segments right to left, segment 0 rightmost |
| Margins | at least 5 cm top, 2 cm left/right/bottom, 1 cm between segments, wider between 3 and 4, 1 cm quiet zone |
| Print scaling | 97% assumed |
| Page barcode | CODE128C, 16 digits, on every page |

The 16-digit page barcode for eCH-0196 is form-nr(3), version(2),
organisation(5), page(3), 2D-barcode-sheet flag(1), orientation(1),
reading-direction(1).

The root `id` attribute per Beilage 2 section 2.1 is country(2), organisation(5)
or UID(12), page(2), AHVN13(13), `YYYYMMDD` cut-off date (normally `YYYY1231`),
sequence(2), with no separators.
It is an `xs:ID`, so it must start with a letter, which the `CH` prefix
satisfies.

### Rounding

eCH-0196 is specific, and this does not fall out of `really-safe-money` for
free:

* Round only after summing: "Gerundet wird nur nach der Summenbildung."
* Individual positions are carried at their original value, unrounded:
  "Einzelpositionen (Steuerwerte, Erträge) sind in den Originalwerten ohne
  Rundung zu übernehmen."
* Amounts below 100 carry 3 decimal places, amounts of 100 or more carry 2.
* Rounding is DIN 1333, that is half away from zero, not banker's rounding.
* All Steuerwerte are in Swiss francs.

The XSD constrains none of this: the decimal types carry no `fractionDigits`,
and `positive-decimal` only adds `minInclusive="0"`.
So the schema will not catch a rounding mistake and the tests have to.

### Structure of the statement

`taxStatement` carries required attributes `id`, `creationDate`, `taxPeriod`,
`periodFrom`, `periodTo`, `canton`, `totalTaxValue`, `totalGrossRevenueA`,
`totalGrossRevenueB`, `totalWithHoldingTaxClaim`, and optional `country`
(default `CH`) and `totalGrossRevenueACanton` / `totalGrossRevenueBCanton`.
The `Canton` variants are only given when they differ from the federal value.

Children, in order: `institution` (once), `client` (one or more),
`accompanyingLetter`, `listOfBankAccounts`, `listOfLiabilities`,
`listOfExpenses`, `listOfSecurities`, then `xs:any` from another namespace,
which is where an enveloped XMLDSig would go.

Rubrik A is revenue with a Verrechnungssteuer claim, Rubrik B is revenue
without one.
`withHoldingTaxClaim` is the amount of that claim, which for ordinary Swiss
interest is 35% of `grossRevenueA`.

The four lists are built the same way: per-entry detail plus subtotals, with the
statement totals formed by summing the list subtotals.

```
bankAccountType
  bankAccountName (max 40, required) . bankAccountCountry . bankAccountCurrency
  iban? . bankAccountNumber? . openingDate? . closingDate?
  totalTaxValue . totalGrossRevenueA . totalGrossRevenueB . totalWithHoldingTaxClaim
  taxValue?  referenceDate . balanceCurrency . balance? . exchangeRate? . value
  payment*   paymentDate . amountCurrency . amount? . exchangeRate?
             grossRevenueA . grossRevenueB . withHoldingTaxClaim
```

`liabilityAccountType` is the same shape for accounts with a negative balance
(the Schuldenverzeichnis, Ziffer 470 and Schuldzins Ziffer 250), but carries
only `totalTaxValue` and `totalGrossRevenueB`, both `positive-decimal`.

`expenseType` covers Vermögensverwaltungskosten and needs an `expenseType`
code from an enumeration of 1 to 44 plus 99, documented in the main standard.

Version 1 is scoped to `listOfBankAccounts`.
`listOfLiabilities` is a cheap follow-up if there are accounts with negative
balances.
`listOfSecurities` needs ESTV Kursliste valuations and is a separate project.

## The actual design work: ledger to eCH-0196

`TaxesReport` already covers the balance side.
`assetAccountBalances :: Map (Currency ann) (Amount, Amount)` together with
`taxesReportConversionRates` gives `balance`, `exchangeRate` and `value`
directly, and 31 December of the report year is the reference date.

Four things are missing:

1. Account identity.
   Country, currency, IBAN and a display name of at most 40 characters.
   A new `TaxesInput` field mapping each asset `AccountName` to this metadata.
2. Interest per account.
   `taxesReportRevenues` is business revenue, not bank interest, and carries no
   account attribution.
3. Rubrik A versus B.
   A tag, following the existing `taxesInputTagDeductible` pattern, plus the
   withheld amount.
4. Canton.
   Required on `taxStatement`, and `TaxesInput` has no such field;
   `ETax.hs` hardcodes `headerCanton = Nothing` and its only
   `CantonAbbreviation` constructor is Zurich.

The totals are redundant sums at three levels (`bankAccount`,
`listOfBankAccounts`, `taxStatement`), which is what the `Validity` instance for
`TaxesReport` already does for its own totals.
Each level gets a `declare`, plus one for
`withHoldingTaxClaim == 0.35 * grossRevenueA`.

## Known bug to fix first

`parseTaxesInput` in `Report/Taxes/Types.hs` binds `taxesInputLastName` from
`conf "first-name"` and `taxesInputFirstName` from `conf "last-name"`.
The two are swapped, and the help strings are swapped to match, so it reads
plausibly.

It is visible in the committed golden: `test_resources/example/switzerland.yaml`
says `first-name: John` and `last-name: Doe`, and
`test_resources/example/taxes.xml` contains
`<officialName>John</officialName><firstName>Doe</firstName>`, where
`officialName` is the surname.

It reaches the typst README too, so it survives deleting the eCH-0119 output and
has to be fixed on its own.

`ETaxSpec` is the only golden test over the taxes pipeline; `TaxesSpec` is
property tests only.
So deleting the eCH-0119 output removes the sole end-to-end golden coverage of
the command, and a replacement golden over the typst `Input` JSON is needed
anyway.
That same golden is the regression test for the name swap, so write it before
the fix, confirm it shows the swap, then fix.

## Steps

Each step is meant to stand alone as a commit.

- [ ] 0. Golden the typst `Input` JSON for the taxes scenarios, confirm it
      records the swapped names, then fix `parseTaxesInput`.
      This restores end-to-end coverage before step 1 removes the only other
      golden.
- [ ] 1. Delete the eCH-0119 machinery.
      `Report/Taxes/ETax.hs` (323 lines), `test/.../Taxes/ETaxSpec.hs` (57),
      both `test_resources/*/taxes.xml` goldens, the `xmlFile` do-block in
      `Command/Taxes.hs` with its `xmllint` call, the `ech0119*` helpers in
      `XML.hs`, the three re-exports in `Report/Taxes.hs`, the
      `eCH-0119-4-0-0.xsd` entry and its catalog lines (currently duplicated),
      and `nix/schema-patches/eCH-0119-4-0-0.patch`, which is the only patched
      schema in the repository.
      Twelve of the twenty-four entries in `nix/schemas.nix` become unused:
      every French `-f` variant plus eCH-0006, eCH-0135, eCH-0097-3, eCH-0097-5
      and eCH-0010-5.
      Drop the patching workflow from `assets/schemas/README.md` with them.
      `Schema.hs`, `withEmbeddedSchemaDir`, the core of `XML.hs` and the
      eCH-0217 closure all stay, because VAT uses them and eCH-0196 reuses them.
- [ ] 2. Schemas.
      Add the three XSDs to `nix/schemas.nix` with the hashes above and the
      catalog entries to `assets/schemas/catalog.xml`.
      Done when `nix build` reproduces and `xmllint` resolves offline.
- [ ] 3. Types.
      `Report/Taxes/ESteuerauszug/Types.hs` with `TaxStatement`, `Institution`,
      `Client`, `BankAccount`, `TaxValue` and `Payment`, carrying the sum and
      withholding invariants in their `Validity` instances.
      `GenValid` instances in `centjes-gen`, with `genValidSpec`.
- [ ] 4. Input.
      Extend `TaxesInput` with the per-account metadata, the withholding tag and
      the canton, parsed with `opt-env-conf` like the existing fields.
- [ ] 5. Rounding.
      A tested top-level function for the eCH-0196 rule, since the schema does
      not enforce it and it is wrong by default.
- [ ] 6. Producer.
      `Report/Taxes/ESteuerauszug.hs` exposing
      `produceTaxStatement :: UTCTime -> TaxesReport ann -> Validation (TaxesError ann) TaxStatement`.
      A `Validation` rather than a `Maybe`, so a missing IBAN can name its
      account.
- [ ] 7. XML.
      `ToElement` instances on top of `Centjes.Switzerland.XML`, with a new
      `ech0196Element` helper, and the root `id` built per Beilage 2 section
      2.1.
      Validated by the existing embedded-schema `xmllint` call.
- [ ] 8. Barcodes.
      `Report/Taxes/Barcode.hs`: zlib best compression, chunk at 450 bytes,
      shell out to `zint` per segment the way `Typst.hs` shells out to typst,
      assert 35 rows via `--dump`, and derive the 4-triplet file ID
      deterministically from the document ID.
      Plus the 16-digit CODE128C page barcode.
      Add `zint` to the Nix build and development shell alongside `typst` and
      `xmllint`.
- [ ] 9. PDF.
      A new `assets/esteuerauszug.typ`: portrait statement page, then landscape
      barcode sheets honouring the eCH-0270 margins, each segment placed at
      12.18 cm by 2.8 cm.
- [ ] 10. Packet.
      Add the PDF to `createZipFile` in `Command/Taxes.hs`, and state in
      `README.pdf` that this is the file to upload.
- [ ] 11. Make `README.pdf` list values keyed by Ziffer, in the order they are
      typed into ZHprivateTax.
      Useful this season even if the barcode path stalls.
      See the appendix for the mapping.

## Feedback loops

1. `cabal build centjes-switzerland --ghc-options=-Werror`
2. `cabal test centjes-switzerland`, covering `genValidSpec`, the typst `Input`
   golden, a golden eCH-0196 XML, and a golden `zint --dump` per segment.
   The dump is deterministic, so the barcode matrices are asserted exactly
   without needing a decoder.
3. `nix flake check`
4. One import into ZHprivateTax.
   This one cannot be automated, which is the reason to be ready well before the
   March deadline.

## Open risks

* `PDFMacroFileName`.
  Beilage 2 section 2.2 puts the document ID in `PDFMacroFileName` and the
  random 4-integer value in `PDFMacroFileId`, and zint provably cannot set the
  former: its `--structapp` takes only index, count and the shared ID.
  The decoded reference statements in the prior art flag only the file ID as
  load-bearing, so this is probably fine; if ZHprivateTax rejects the import,
  this is the first thing to check.
  The fallback is a PDF417 encoder in Haskell, which would also be easier to
  property-test and would remove the zint dependency.
* Signature.
  eCH-0196 requires an enveloped XMLDSig so that "nachträgliche Manipulationen
  am Steuerauszug ausgeschlossen werden können", and the importer checks whether
  one is present and, depending on that, whether the institution's signature is
  correct.
  Unsigned self-issued statements import in practice.
  The `xs:any namespace="##other"` slot at the end of `taxStatementType` is
  where it goes if it turns out to be needed.
* Institution identity.
  `institution/@name` should say plainly that the statement is self-issued, and
  the organisation field of the page barcode must not carry a real bank's
  clearing number.
* Testing the import out of season.
  ZHprivateTax needs an AGOV login and an open tax period.
  If the period is closed, the import test is a January gate and everything
  before it is built blind.

## Appendix: eCH-0119 attribute to Ziffer

eCH-0119's field tables name the Ziffer for each attribute, which is what makes
step 11 mechanical.
The standard carries around 138 such references; the ones that matter here:

| eCH-0119 attribute | Form position | Ziffer |
| --- | --- | --- |
| `employedMainRevenue` | 1.1 Haupterwerb unselbstständig | 100, 101 |
| `employedSidelineRevenue` | 1.2 Nebenerwerb unselbstständig | 102, 103 |
| `selfemployedMainRevenue` | 2.1 Haupterwerb selbständig | 120, 121 |
| `selfemployedSidelineRevenue` | 2.2 Nebenerwerb selbstständig | 122, 123 |
| `securitiesRevenue` | 4.1 Ertrag aus Wertschriften | 150 |
| `totalAmountRevenue` | 7. Total der Einkünfte | 199 |
| `ticketCostPublicTransport` | 1.1 Abonnementkosten für ÖV | 201, 221 |
| `bicycleOrSmallMotorbike` | 1.2 Fahrrad, Kleinmotorrad | 202, 222 |
| `totalAmountJobExpenses` | 7. Total Berufsauslagen | 220, 240 |
| `amountLiabilitiesInterest` | 12. Schuldzins | 250 |
| `provision3aPartner1Deduction` | 14.1 Säule 3a, Partner 1 | 260 |
| `provision3aPartner2Deduction` | 14.2 Säule 3a, Partner 2 | 261 |
| `finalDeduction` | C. Abzug (Versicherungsprämien) | 270 |
| `jobOrientedFurtherEducationCost` | Weiterbildungskosten | 291 |
| `totalAmountDeduction` | 18. Total der Abzüge | 299 |
| `expenseFranchise` | A.1. Selbstbehalt | 300 |
| `expenseDoctor` | A.2. Arzt und Medikamente | 301 |
| `expenseDentist` | A.3. Zahnarztkosten | 302 |
| `expenseNursingStaff` | A.4. Pflegepersonal | 303 |
| `expenseHospital` | A.5. Aufenthalt in Spitälern | 304 |
| `expenseTherapy` | A.6. Therapie/Kur | 305 |
| `expenseTotalAmount1` | A. Total der Aufwendungen | 317 |
| `allowanceTotalAmount1` | B. Total der Vergütung Dritter | 318 |
| `calculationDeduction` | E. Abzug (Krankheitskosten) | 320 |
| `netIncome` | 21. Nettoeinkommen | 310 |
| `adjustedNetIncome` | 23. Reineinkommen | 350 |
| `totalTaxValue` (Wertschriften) | Steuerwert | 400 |
| `movablePropertyVehicle` | 30.4 Motorfahrzeuge | 412 |
| `selfEmployedLiveStock` | 32.4 Viehhabe | 433 |
| `totalAmountAssets` | 33. Total Vermögenswerte | 460 |
| `totalAmountLiabilities` | 34. Schulden | 470 |
| `subtotalGrossRevenueA1` | Bruttoerträge A | 539 |
| `withholdingTax` | Verrechnungssteueranspruch | 540 |
| `subtotalGrossRevenueB` | Bruttoerträge B | 542 |
| `privateHealthInsurance` | A.1. Private Krankenversicherung | 601 |
| `privateAccidentInsurance` | A.2. Private Unfallversicherung | 602 |
| `interestSavings` | A.4. Zinsen von Sparkapitalien | 604 |
| `deductionChild` | B.3. Abzug für Kinder | 613 |
| `totalPrivateLiabilities` | A. Total der Privatschulden | 3200 |
| `totalPrivateLiabilitiesInterest` | A. Total des Privatschuldenzinses | 3201 |
| `totalBusinessLiabilities` | B. Total der Geschäftsschulden | 3202 |

Ziffern 150, 400, 539, 540 and 542 are the ones the eCH-0196 import fills, so
they drop out of the typing list once the barcode path works.
