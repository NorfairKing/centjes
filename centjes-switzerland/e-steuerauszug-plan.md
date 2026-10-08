# Plan: produce an uploadable eCH-0196 E-Steuerauszug from `centjes-switzerland taxes`

## Goal

`centjes-switzerland taxes` additionally emits `e-steuerauszug.pdf` into the
packet: a human-readable statement page followed by eCH-0270 barcode sheets
carrying an eCH-0196 E-Steuerauszug.
That one file is uploaded in ZHprivateTax under "eSteuerauszug importieren",
which fills the Wertschriftenverzeichnis without manual entry.

This is the only machine-readable upload channel the canton of Zurich exposes.

## Why not just upload the eCH-0119 XML

There is no channel for it.
eCH-0119 defines only the XML structure and explicitly disclaims both transport
("Der Standard befasst sich nicht im Detail mit der Thematik der Übermittlung
der Daten, des Systemaufbaus und der technischen Umsetzung der Gesamtlösung")
and barcode generation ("Der Standard liefert keine Möglichkeit einen Barcode zu
erzeugen").
Its use-case diagram does include an upload from a declaration application to a
cantonal backend, but each canton builds that channel itself and Zurich publishes
none.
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

The eCH-0119 XML stays in the packet as an archive of what was declared, and as
the structured model behind the Ziffer list.
It is not a submission artefact and the packet README should say so.

## Official documentation

| Document | Purpose | Location |
| --- | --- | --- |
| eCH-0196 V2.2.0 E-Steuerauszug | the standard; semantics of every field | <http://www.ech.ch/sites/default/files/dosvers/hauptdokument/STAN_d_DEF_2022-06-07_eCH-0196_V2.2.0_E-Steuerauszug_.pdf> |
| eCH-0196 V2.2.0 Technische Wegleitung (Beilage 1) | process, XMLDSig, signature checking | <http://www.ech.ch/sites/default/files/dosvers/beilagen/BEIL1_d_DEF_2022-06-07_eCH-0196_V2.2.0_Technische%20Wegleitung.pdf> |
| eCH-0196 Barcode-Generierung (Beilage 2) | normative barcode parameters, root ID, CODE128C layout | <https://www.ech.ch/sites/default/files/dosvers/beilagen/BEIL2_d_DEF_2022-06-07_eCH-0196_V2.0.0_Barcode%20Generierung%20-%20Technische%20Wegleitung.pdf> |
| eCH-0270 V1.0.0 Barcode-Generierung | successor spec; sheet placement and margins | <https://www.ech.ch/sites/default/files/imce/eCH-Dossier/eCH-Dossier_PDF_Publikationen/Hauptdokument/STAN_d_DEF_2024-11-04_eCH-0270_V1.0.0_Barcode%20Generierung.pdf> |
| eCH-0196 2.2 XSD | the schema to validate against | <https://share.ech.ch/xmlns/eCH-0196/2.2/eCH-0196-2-2.xsd> |
| eCH-0119 V4.0.0 E-Tax Filing | Ziffer mapping per field | <https://www.ech.ch/sites/default/files/dosvers/hauptdokument/STAN_d_DEF_2021-03-08_eCH-0119_V4.0.0_E-Tax%20Filing_1.pdf> |
| Wegleitung ZH 2025 | the canton's own description of the import, and the Ziffern | <https://www.zh.ch/content/dam/zhweb/bilder-dokumente/themen/steuern-finanzen/steuern/natuerlichepersonen/2025/est-wegleitungen-uj/305%20Wegleitung%20ZH%202025%20UJ%20bf%20DEF.pdf> |
| ZHprivateTax FAQ | what the portal accepts | <https://zhprivatetax.ch/app/uploads/2025/12/FAQs_ZHprivateTax-1.pdf> |

The canton states the payoff itself in the Wegleitung:
"Sie können diesen eSteuerauszug in eine der Steuerdeklarationslösungen Online
oder Offline importieren und müssen sämtliche Angaben somit nicht mehr eingeben."

### Prior art worth reading before writing code

* <https://github.com/jvonscheidt/ibkr-etaxstatement> produces eCH-0196 plus an
  eCH-0270 barcode PDF from an Interactive Brokers export and reports it
  importing into ZHprivateTax.
  Its notes come from decoding real accepted statements; most usefully, it
  records that a single-codeword Macro file ID is rejected by ZHprivateTax.
* <https://github.com/zdavatz/taxtsueri> generates eCH-0119 for Zurich and
  independently concludes there is no open upload API for it.

## Established by experiment

Checked by running the tools, not read off a document:

* A self-issued statement validates against the XSD.
  `institutionType` requires only `name`; `uid` and `lei` are optional.
  No clearing number and no signature are needed to satisfy the schema.
* The schema closure is eCH-0007/6, eCH-0008/3, eCH-0010/7 and eCH-0097/4.
  eCH-0007-6-0 and eCH-0008-3-0 are already fetched in `nix/schemas.nix`.
  Unlike eCH-0119 the imports carry `schemaLocation`, so no patch is needed.
* `zint` (nixpkgs `zint-qt`) covers both barcodes.
  `--barcode=55 --binary --cols=13 --rows=35 --secure=4 --structapp=I,C,ID
  --noquietzones --scale=0.5 --height=35` yields exactly the 290x35 px native
  image eCH-0270 section 2.2.3 asks for.
  A 12-digit `--structapp` ID is exactly the "4 Integer" `PDFMacroFileId`, and
  zint enforces the range itself: triplet values outside 000 to 899 are refused.
* zint treats `--rows=35` as a minimum and silently grows past it: 450 bytes of
  payload give 35 rows, 500 give 36, 560 give 40.
  Growing past 35 breaks the fixed six-segments-per-sheet layout, so chunk at
  450 bytes or less and assert that `--dump` returns exactly 35 lines.
* The whole chain works end to end: statement XML, zlib level 9 (payload starts
  `78 da`, not raw deflate), chunk, two segments, two 290x35 images.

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

From eCH-0270 section 2.2 and eCH-0196 Beilage 2 section 2.2:

| Parameter | Value |
| --- | --- |
| Symbology | PDF417 Structured Append, ISO/IEC 24728 |
| Compression | ZLIB, best compression, over the XML |
| Geometry | 13 columns, 35 rows, EC level 4, 6 segments per A4 sheet |
| Native image | 290x35 px; element 0.04 to 0.042 cm wide, 0.08 cm high |
| Last segment | padded to 35 rows |
| Macro fields | `PDFMacroFileName` is the document ID, `PDFMacroFileId` is 4 integers each 0 to 899 |
| Sheets | landscape, segments right to left, segment 0 rightmost |
| Margins | at least 5 cm top, 2 cm left/right/bottom, 1 cm between segments, wider between 3 and 4, 1 cm quiet zone |
| Print scaling | 97% assumed |
| Page barcode | CODE128C, 16 digits, on every page |

The 16-digit page barcode for eCH-0196 is form-nr(3), version(2), organisation(5),
page(3), 2D-barcode-sheet flag(1), orientation(1), reading-direction(1).

The root `id` attribute per Beilage 2 section 2.1 is country(2), organisation(5)
or UID(12), page(2), AHVN13(13), `YYYYMMDD` cut-off date (normally `YYYY1231`),
sequence(2).
It is an `xs:ID`, so it must start with a letter.

## The actual design work: ledger to eCH-0196

The barcode machinery is mechanical.
The design question is what the ledger has to be able to say.

`bankAccountType` needs, per account:

```
bankAccountName (max 40) . bankAccountCountry . bankAccountCurrency . iban?
  taxValue:  referenceDate . balanceCurrency . balance . exchangeRate . value
  payment*:  paymentDate . amountCurrency . amount . exchangeRate
             grossRevenueA . grossRevenueB . withHoldingTaxClaim
```

`TaxesReport` already covers the balance side.
`assetAccountBalances :: Map (Currency ann) (Amount, Amount)` together with
`taxesReportConversionRates` gives `balance`, `exchangeRate` and `value`
directly, and the year-end date is the reference date.

Three things are missing:

1. Account identity.
   Country, currency, IBAN and a display name of at most 40 characters.
   A new `TaxesInput` field mapping each asset `AccountName` to this metadata.
2. Interest per account.
   `taxesReportRevenues` is business revenue, not bank interest, and carries no
   account attribution.
3. Kolonne A versus B.
   A is revenue from which 35% Verrechnungssteuer was withheld and is reclaimed;
   B is revenue without it.
   A tag, following the existing `taxesInputTagDeductible` pattern.

The totals are redundant sums at three levels (`bankAccount`,
`listOfBankAccounts`, `taxStatement`), which is what the `Validity` instance for
`TaxesReport` already does for its own totals.
Each level gets a `declare`, plus one for
`withHoldingTaxClaim == 0.35 * grossRevenueA`.

Version 1 is scoped to `listOfBankAccounts`.
`listOfSecurities` (`securityDepotType`, `securityStockType`,
`securityPaymentType`) needs ESTV Kursliste valuations and is a separate
project.

## Steps

Each step is meant to stand alone as a commit.

- [ ] 1. Schemas.
      Add the three XSDs to `nix/schemas.nix` with the hashes above and the
      catalog entries to `centjes-switzerland/assets/schemas/catalog.xml`.
      Done when `nix build` reproduces and `xmllint` resolves offline.
- [ ] 2. Types.
      `Report/Taxes/ESteuerauszug/Types.hs` with `TaxStatement`, `Institution`,
      `Client`, `BankAccount`, `TaxValue` and `Payment`, carrying the sum and
      withholding invariants in their `Validity` instances.
      `GenValid` instances in `centjes-gen`, with `genValidSpec`.
- [ ] 3. Input.
      Extend `TaxesInput` with the per-account metadata and the withholding tag,
      parsed with `opt-env-conf` like the existing fields.
- [ ] 4. Producer.
      `Report/Taxes/ESteuerauszug.hs` exposing
      `produceTaxStatement :: UTCTime -> TaxesReport ann -> Validation (TaxesError ann) TaxStatement`.
      A `Validation` rather than a `Maybe`, so a missing IBAN can name its
      account.
- [ ] 5. XML.
      `ToElement` instances on top of `Centjes.Switzerland.XML`, with a new
      `ech0196Element` helper, and the root `id` built per Beilage 2 section 2.1.
      Validated by the existing embedded-schema `xmllint` call.
- [ ] 6. Barcodes.
      `Report/Taxes/Barcode.hs`: zlib best compression, chunk at 450 bytes,
      shell out to `zint` per segment the way `Typst.hs` shells out to typst,
      assert 35 rows via `--dump`, and derive the 4-triplet file ID
      deterministically from the document ID.
      Plus the 16-digit CODE128C page barcode.
- [ ] 7. PDF.
      A new `assets/esteuerauszug.typ`: portrait statement page, then landscape
      barcode sheets honouring the eCH-0270 margins, each segment placed at
      12.18 cm by 2.8 cm.
- [ ] 8. Packet.
      Add the PDF to `createZipFile` in `Command/Taxes.hs`, and state in
      `README.pdf` that this is the file to upload and that the XML is not.

Worth doing alongside, and useful this season even if the barcode path stalls:

- [ ] 9. Make `README.pdf` list values keyed by Ziffer.
      The eCH-0119 field tables already map each attribute to its form number
      (for instance `ticketCostPublicTransport` to Ziffer 201 and 221), so the
      packet can emit the numbers in the order they are typed into
      ZHprivateTax.

## Feedback loops

1. `cabal build centjes-switzerland --ghc-options=-Werror`
2. `cabal test centjes-switzerland`, covering `genValidSpec`, a golden XML, a
   golden `zint --dump` per segment so the barcodes are asserted deterministically
   without diffing images, and a roundtrip property from chunking through zint
   and back to the original bytes.
3. `nix flake check`
4. One import into ZHprivateTax.
   This one cannot be automated, which is the reason to be ready well before the
   March deadline.

## Open risks

* `PDFMacroFileName`.
  Beilage 2 section 2.2 puts the document ID in `PDFMacroFileName` and the
  random 4-integer value in `PDFMacroFileId`, but zint's command line exposes
  only the file ID.
  The decoded reference statements in the prior art flag only the file ID as
  load-bearing, so this is probably fine; if ZHprivateTax rejects the import,
  this is the first thing to check.
  The fallback is a PDF417 encoder in Haskell, which would also be easier to
  property-test.
* Signature.
  eCH-0196 requires an enveloped XMLDSig so that "nachträgliche Manipulationen
  am Steuerauszug ausgeschlossen werden können", and the importer checks whether
  one is present.
  Unsigned self-issued statements import in practice.
  The `xs:any namespace="##other"` slot at the end of `taxStatementType` is
  where it goes if it turns out to be needed.
* Institution identity.
  `institution/@name` should say plainly that the statement is self-issued, and
  the organisation field of the page barcode must not carry a real bank's
  clearing number.
