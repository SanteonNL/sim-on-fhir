# Modelleerworkflow SIM-on-FHIR

Gebruik deze workflow als een indicator gegevens nodig heeft die nog niet in
het SIM Logical Model of het FHIR-profiel staan. Je werkt in drie stappen:
**gegevens bepalen → SIM Logical Model bijwerken → DataRequirements vastleggen**.
Daarna genereer en controleer je het resultaat.

Als voorbeeld gebruiken we **K3.6.3** (calprotectine vóór een scopie).

| Map | Wat staat erin | Pas je aan? |
|---|---|---|
| `input/fsh/sim/` | SIM Logical Models, met hun mappings (1 t/m 3) | Ja |
| `input/fsh/fhir/` | Santeon FHIR-profielen (`<Resource>San.fsh`) | Alleen bij een extra profielregel of Mapping 2 |
| `input/fsh/definitions/` | `DataRequirements.fsh`, `ObservationDefinitions.fsh`, `external-definitions.yaml` | Ja |
| `input/fsh/datasets/` | Eén bestand per dataset (`sb-ibd.fsh`, ...) | Ja |
| `input/fsh/generated/` en het blok Mapping 1 in elk profiel | Output van de generator | **Nooit** |

## 1. Bepaal welke gegevens de indicator nodig heeft

Zoek de leidende indicatordefinitie op in de **HipsETL**-repository:

- `indicatoren/definities/sb-<dataset>/<indicator>.yaml`

Noteer:

- **Populatie:** wie telt mee (dit hoort meestal al bij de cohort-Group van de dataset).
- **Filters:** codes, periode en voorwaarden, zoals `date ≥ 2018-01-01`.
- **Velden:** welke gegevens de berekening nodig heeft, per FHIR-resource.
- **Relaties:** voorwaarden tussen gegevens die FHIR niet kan zoeken, zoals
  "binnen 90 dagen vóór de scopie" of "laatste meting per patiënt". Die worden
  later een `postFilter`.

*K3.6.3:* scopieën (`Procedure`, uit K3.1.2) en calprotectinemetingen
(`Observation`, LOINC `38445-3`, vanaf 2018) met `code`, `value[x]`,
`effective[x]` en `subject`; relatie: meting binnen 90 dagen vóór de scopie.

## 2. Controleer en vul het SIM Logical Model aan

### 2.1 Hergebruik wat er al is

Zoek per benodigd veld het SIM-element op in `input/fsh/sim/SIM<Bouwblok>.fsh`
en controleer in **Mapping 3** naar welk FHIR-element het gaat. Staan alle
velden er al, met het juiste FHIR-doelpad? Ga dan direct naar stap 3.

### 2.2 Voeg een ontbrekend veld toe

Werk in het Logical Model van het juiste bouwblok. Voeg het element toe met
naam, cardinaliteit, datatype, korte omschrijving en eventueel een binding:

```fsh
* MetingDatumTijd 0..1 dateTime "Datum en eventueel tijd van het meetmoment"
* MetingNaam from ObservationCodesSan (required)
```

Leg daarna in hetzelfde bestand de drie mappings vast:

| Mapping | Wat leg je vast | Voorbeeld |
|---|---|---|
| **1. SIM CSV** | De bronkolom: `"<CSV-bestand>;<kolom>"` | `* MetingDatumTijd -> "AlgemeneMeting;MetingDatumTijd"` |
| **2. Nictiz GBB** | De vergelijking met het GBB-afsprakenmodel en de referentieversie. Gebruik `Equivalent` als het overeenkomt, of 🟡 met korte uitleg bij een verschil of open punt. Ontbreekt een passend GBB-model, licht dat kort toe. | |
| **3. Santeon FHIR** | Het FHIR-doelpad + een toelichting die begint met een conversielabel | `* MetingDatumTijd -> "Observation.effectiveDateTime" "Direct: SIM dateTime wordt overgenomen als FHIR dateTime."` |

Gebruik in Mapping 3 een **specifiek** doelpad als het type vastligt
(`Observation.effectiveDateTime`, niet `Observation.effective[x]`).

**Conversielabels.** Begin de toelichting in Mapping 3 met het eerste label dat past:

| Label | Gebruik als |
|---|---|
| `Afleiding` | De waarde wordt berekend, afgeleid of vast ingevuld. Leg de regel of vaste waarde vast. |
| `Structuurconversie` | Velden worden samengevoegd of gesplitst, een ID wordt een `Reference`, of een voorwaarde bepaalt het doelpad. |
| `Terminologieconversie` | Codes worden vertaald naar een ander codesysteem. Verwijs naar de ConceptMap of transformatiespecificatie. |
| `Datatypeconversie` | Alleen het datatype verandert. Vermeld bron- en doeltype en wat er met de precisie gebeurt. |
| `Direct` | Eén SIM-waarde vult ongewijzigd één FHIR-element (ook bij andere naam of genest pad). |

Zet aanvullende omzettingen, voorwaarden, de-identificatie en open punten
achter de hoofdomzetting, gescheiden door een puntkomma. Bijvoorbeeld:

`Structuurconversie: BeginDatumTijd en EindDatumTijd vormen samen de FHIR Period; dateshift volgens de transformatiespecificatie.`

### 2.3 Het FHIR-profiel

**Mapping 1 in het profiel genereer je, die schrijf je niet.** De generator
neemt Mapping 3 van het Logical Model over tussen
`// BEGIN GENERATED SIM MAPPING` en `// END GENERATED SIM MAPPING` in
`input/fsh/fhir/<Resource>San.fsh`.

Pas het profiel alleen met de hand aan als:

- er een afgesproken FHIR-eis is die de parent niet afdekt (cardinaliteit,
  datatype, terminologiebinding, referentiedoel). Voeg dan een profielregel toe
  onder de profieldefinitie;
- de wijziging de vergelijking met Nictiz nl-core verandert. Werk dan **Mapping 2** bij.

Maak je een **nieuw profiel**, gebruik dan het passende Nictiz nl-core-profiel
als parent (anders de FHIR R4-basisresource) en neem de twee
markeringsregels hierboven op vóór Mapping 2.

### 2.4 Status en open punten

Werk onderaan elk gewijzigd bestand de sectie *Status en openstaande controles* bij:
één `// Status:` per bestand en een `// TODO:` per open punt. Zet een TODO waar
de vraag wordt opgelost: een vraag over de ETL-invulling in het Logical Model,
een vraag over een FHIR-beperking in het profiel.

## 3. Leg de DataRequirements vast

### 3.1 Metingen en codelijsten

- **Meting:** staat de meting nog niet in `input/fsh/definitions/ObservationDefinitions.fsh`?
  Voeg een `ObservationDefinition` toe (code, soort uitslag, eenheid of antwoordenlijst).
- **Codelijst:** een eigen lijst komt in `input/fsh/valuesets/`; een externe lijst
  registreer je met `py -3 _syncDefinitions.py add <url> --key <naam>`.
  Zie [Hoe het werkt](hoe-het-werkt.md#valuesets-lokaal-art-decor-of-nts).

### 3.2 De DataRequirement

Voeg in `input/fsh/definitions/DataRequirements.fsh` een instance toe.
Per resource leg je de zoekfilters (`param`) en de vrij te geven velden
(`element`) vast. Relaties die FHIR niet kan zoeken komen in `postFilter`.

```fsh
Instance: req-k363-calprotectin-before-scopie
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "K3.6.3 Calprotectine voor scopie"
* id = "k363-calprotectin-before-scopie"
* version = "0.1.0"
* title = "K3.6.3 Calprotectine voor scopie"
* description = "Percentage scopieën met een calprotectinemeting in de 90 dagen ervoor."
* requirement[+] = "k312-scopie"                       // hergebruik een andere requirement
* criteria[+].resource = #Observation
* criteria[=].param[+].name = "code"
* criteria[=].param[=].value = "{od:od-calprotectin.code}"
* criteria[=].param[+].name = "date"
* criteria[=].param[=].value = "ge2018-01-01"
* criteria[=].element[+] = "code"
* criteria[=].element[+] = "value[x]"
* criteria[=].element[+] = "effective[x]"
* criteria[=].element[+] = "subject"
* postFilter[+].description = "Meting telt alleen binnen 90 dagen vóór de start van een scopie van dezelfde patiënt."
* postFilter[=].expression = "Observation.effective >= Procedure.performed.start - 90 days and Observation.effective <= Procedure.performed.start and Observation.subject = Procedure.subject"
```

Verwijzingen: `{od:<meting>.code}`, `{vs:<valueset>}` en `{today-18y}`
(zie [Hoe het werkt](hoe-het-werkt.md#een-indicator)). Elk veld onder
`element` moet een FHIR-element zijn waarvoor in stap 2 een SIM-mapping bestaat.

**`param` of `element`?** Onder `param` staan FHIR-zoekparameters, geen
veldnamen. Zo zoekt `date` bij Procedure op `performed[x]` en bij Observation
op `effective[x]`. Zoek per resource op welk element erachter zit, in de tabel
*Search Parameters* van die resource in de FHIR R4-specificatie (voorbeeld voor
Procedure: [Procedure – Search Parameters](https://hl7.org/fhir/R4/procedure.html#search)).
Controleer dat dat element in stap 2 een SIM-mapping heeft, anders vindt de
export niets. Onder `element` staan wél veldnamen.

### 3.3 Opnemen in de dataset

Voeg de `id` toe aan `input/fsh/datasets/<dataset>.fsh`:

```fsh
* requirement[+] = "k363-calprotectin-before-scopie"
```

## 4. Genereer en controleer

Draai vanuit de root van de repository:

```powershell
py -3 _generateFromDefinitions.py
sushi .
py -3 _buildIG.py --no-tx
```

Controleer daarna:

- [ ] **Generator zonder fouten.** Lees elke `WARNING`: een overgeslagen
      mapping betekent meestal een onjuist doelpad in Mapping 3; een melding
      "excludes it (0..0)" betekent dat het profiel een gevraagd veld uitsluit.
- [ ] **Mapping 1** in het profiel bevat het nieuwe doelpad met de juiste toelichting (git diff).
- [ ] **Exportdefinitie** in `input/fsh/generated/<dataset>/`: de `Parameters`
      bevatten het resourcetype (`_type`), de zoekvraag (`_typeFilter`) en de velden (`_elements`).
- [ ] **SUSHI en IG-build** geven geen nieuwe fouten; bekijk nieuwe QA-meldingen.
- [ ] **De-identificatie:** elk nieuw veld en filter valt onder de regels in `input/fsh/deidentification/`.
- [ ] **`// Status:` en `// TODO:`** zijn bijgewerkt in het Logical Model en het profiel.
- [ ] Commit ook de gegenereerde bestanden: CI faalt als ze niet actueel zijn.

## Naslag

| Bron | Toepassing |
|---|---|
| [HL7 FHIR R4](https://hl7.org/fhir/R4/) | Internationale technische standaard |
| [FHIR Shorthand (FSH)](https://hl7.org/fhir/uv/shorthand/) | Syntax voor het schrijven van `.fsh`-bestanden |
| [SUSHI](https://fshschool.org/docs/sushi/) | Compileren van FSH |
