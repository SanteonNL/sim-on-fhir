# Modelleerworkflow SIM-on-FHIR

Begin bij de indicator en zoek de benodigde gegevens op in het huidige SIM. **De betekenis van het gegeven bepaalt het logische bouwblok.** Gebruik het [Nictiz GBB-afsprakenmodel](https://ig.nictiz.nl/gbb/nl/index.html) als referentie voor die keuze. Leg daarna vast hoe het logische element samenhangt met de huidige SIM CSV, de GBB en FHIR.

## 1. Bepaal welke gegevens de indicator nodig heeft

Zoek de leidende indicatordefinitie op in de **HipsETL**-repository:

- `HipsETL/indicatoren/definities/sb-<dataset>/<indicator>.yaml`

Noteer:

- **Populatie:** wie telt mee (dit hoort meestal al bij de cohort-Group van de dataset).
- **Gegevens:** Welke gegevens zijn nodig voor selectie, koppeling en berekening? Zoek de bijbehorende kolommen op in de huidige SIM CSV.
- **Filters:** Welke codes, perioden en voorwaarden gelden? Benoem op welk gegeven elke voorwaarde van toepassing is.
- **Relaties:** Welke gegevens moeten bij elkaar horen en binnen welke termijn? Voorwaarden tussen gegevens die FHIR niet kan zoeken, die worden later een `postFilter`.

Bij K3.6.3 moet je een calprotectinemeting kunnen koppelen aan een scopie van dezelfde patiënt. Daarvoor heb je onder meer het meetmoment en de startdatum van de scopie nodig. Controleer of het zoekvenster metingen tot 90 dagen vóór de eerste toegestane scopiedatum omvat.

## 2. Hergebruik het SIM-element of modelleer wat ontbreekt

**Hergebruik.** Zoek per benodigd veld het SIM-element op in `input/fsh/sim/SIM<Bouwblok>.fsh`. Heeft een bestaand element dezelfde betekenis, hoort het bij het juiste bouwblok en dekken de bestaande mappings het gebruik voor deze indicator? Hergebruik het element. Zijn alle benodigde gegevens gedekt, ga dan naar stap 3.

**Nieuw of gewijzigd gegeven.** Werk per gegeven in deze volgorde:

1. **Bepaal wat de bronwaarde beschrijft.** Gebruik de indicatordefinitie, de betekenis van het SIM-veld en zo nodig de ETL1-transformatie of informatie van data-analisten. Van welk bouwblok is dit een eigenschap?
2. **Kies het logische bouwblok met de GBB als referentie.** Zoek het gegeven op in de gebruikte GBB-versie. Komen betekenis en object overeen, volg dan de GBB-indeling. Ontbreekt een passend element of verschilt de betekenis, kies dan het bouwblok dat het gegeven inhoudelijk beschrijft en licht de keuze toe.
3. **Leg het element en de mappings vast.** Werk in `input/fsh/sim/SIM<Bouwblok>.fsh`. Geef het element een naam, cardinaliteit, datatype, korte omschrijving en waar nodig een terminologiebinding.

```fsh
* MetingDatumTijd 0..1 dateTime "Datum en eventueel tijd van het meetmoment"
* MetingNaam from ObservationCodesSan (required)
```

Leg daarna in hetzelfde bestand de drie mappings vast:

| Mapping in het Logical Model | Wat leg je vast | Voorbeeld |
|---|---|---|
| **1. SIM CSV** | De bronkolom: `"<CSV-model>;<veld>"` | `* MetingDatumTijd -> "AlgemeneMeting;MetingDatumTijd"` |
| **2. Nictiz GBB** | Hebben het SIM-element en het GBB-element dezelfde betekenis? De vergelijking met het GBB-afsprakenmodel en de referentieversie. Gebruik `Equivalent` als het overeenkomt, of 🟡 met korte uitleg bij een verschil, een open punt of een ontbrekend GBB-element. Ontbreekt een passend GBB-model, licht dat kort toe. | `* UitvoerderSpecialisme -> "Procedure.participations.performer[x]" "🟡 Verschil in reikwijdte: UitvoerderSpecialisme beschrijft alleen het medisch specialisme van de uitvoerder. Het GBB-element beschrijft de uitvoerder en kan onder meer een PractitionerRole zijn."` |
| **3. Santeon FHIR** | Welk FHIR-element hoort bij dit SIM-element? Leg het FHIR-doelpad en het toepasselijke conversielabel vast. Licht de weergave toe als die uit het doelpad alleen onvoldoende blijkt. Benoem verschillen tussen de CSV- en FHIR-representatie als die gevolgen hebben voor het vullen of interpreteren van de waarde. | `* MetingDatumTijd -> "Observation.effectiveDateTime" "Direct: SIM dateTime wordt overgenomen als FHIR dateTime."` |

**Conversielabels.** Begin de toelichting in Mapping 3 met het eerste label dat past:

| Label | Gebruik als |
|---|---|
| `Direct` | Eén SIM-element correspondeert rechtstreeks met één FHIR-element en er is voor deze mapping geen afzonderlijke omzetregel nodig. Licht relevante verschillen in waardelijst of interpretatie toe. |
| `Structuurconversie` | Velden worden samengevoegd of gesplitst, een ID wordt een `Reference`, of een voorwaarde bepaalt het doelpad. |
| `Terminologieconversie` | Een broncode wordt volgens een omzetregel vertaald naar een doelcode, binnen hetzelfde codesysteem of tussen verschillende codesystemen. Verwijs naar de ConceptMap of transformatiespecificatie. |
| `Datatypeconversie` | Alleen het datatype verandert. Vermeld bron- en doeltype en wat er met de precisie gebeurt. |
| `Afleiding` | Een regel bepaalt welke waarde wordt ingevuld, bijvoorbeeld via een berekening of een afgesproken vaste waarde. Vermeld de regel of de vaste waarde. |

Zet aanvullende omzettingen, voorwaarden, de-identificatie en open punten
achter de hoofdomzetting, gescheiden door een puntkomma. Bijvoorbeeld:

`Structuurconversie: BeginDatumTijd en EindDatumTijd vormen samen de FHIR Period; dateshift volgens de transformatiespecificatie.`

## 3. Het FHIR-profiel
**FHIR-profiel.** Kies bij een nieuw profiel een passende nl-core-parent. Is er geen passend nl-core-profiel, kies dan een passend eu-core-profiel. Gebruik de FHIR R4-basisresource als ook eu-core geen passend profiel biedt. Licht je keuze kort toe. Controleer of de parent de afgesproken eisen afdekt. Voeg alleen een handmatige profielregel toe als de parent een afgesproken eis onvoldoende afdekt. Neem de blueprint van een bestaand profiel over, inclusief het gegenereerde mappingblok. De generator gebruikt Mapping 3 van het Logical Model om in `input/fsh/fhir/<Resource>San.fsh` de omgekeerde SIM-herkomstmapping te genereren tussen `// BEGIN GENERATED SIM MAPPING` en `// END GENERATED SIM MAPPING`.

## 4. Leg de DataRequirements vast

### 4.1 Metingen en codelijsten

- **Meting:** staat de meting nog niet in `input/fsh/definitions/ObservationDefinitions.fsh`?
  Voeg een `ObservationDefinition` toe (code, soort uitslag, eenheid of antwoordenlijst).
- **Codelijst:** een eigen lijst komt in `input/fsh/valuesets/`; een externe lijst
  registreer je met `py -3 _syncDefinitions.py add <url> --key <naam>`.
  Zie [Hoe het werkt](hoe-het-werkt.md#valuesets-lokaal-art-decor-of-nts).

### 4.2 De DataRequirement

Voeg in `input/fsh/definitions/DataRequirements.fsh` een instance toe.
Per resource leg je de zoekfilters (`param`) en de vrij te geven velden
(`element`) vast. Relaties die FHIR niet kan zoeken komen in `postFilter`.

```fsh
Instance: req-k363-calprotectin-before-scopie
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "K3.6.3 Calprotectine voor scopie"
Description: "Share of adult IBD patients with a scopie that was preceded by a faecal calprotectin measurement within 90 days."
* id = "k363-calprotectin-before-scopie"
* version = "0.1.0"
* title = "K3.6.3 Calprotectine voor scopie"
* description = "Percentage volwassen IBD-patiënten met een scopie bij wie binnen 90 dagen vóór een scopie ten minste één fecaal calprotectinemeting is gedaan."
* criteria[+].resource = #Procedure
* criteria[=].param[+].name = "code"
* criteria[=].param[=].coding[+] = $NZaZorgactiviteit#034620 "Diagnostische endoscopie van oesofagus, maag en/of duodenum met behulp van flexibele endoscoop, eventueel inclusief biopten of antroduodenale manometrie."
* criteria[=].param[=].coding[+] = $NZaZorgactiviteit#034686 "Diagnostische endoscopie van het colon met behulp van flexibele endoscoop, eventueel inclusief biopten, poliepectomie of colonmanometrie."
* criteria[=].param[=].coding[+] = $NZaZorgactiviteit#034690 "Diagnostische endoscopie alleen van het sigmoïd met behulp van een flexibele endoscoop, inclusief eventuele biopten en poliepectomie."
* criteria[=].param[=].coding[+] = $NZaZorgactiviteit#035582 "Diagnostische laparoscopie, inclusief eventuele proefexcisie(s) (excl. bij vruchtbaarheidsproblematiek, zie 035583)."
* criteria[=].param[+].name = "date"
* criteria[=].param[=].value = "ge2018-01-01"
* criteria[=].element[+] = "code"
* criteria[=].element[+] = "performed[x]"
* criteria[=].element[+] = "subject"
* criteria[=].element[+] = "performer"
* criteria[=].element[+] = "basedOn"
// Calpro: 90 dagen vóór de eerste mogelijke scopie.
* criteria[+].resource = #Observation
* criteria[=].param[+].name = "code"
* criteria[=].param[=].value = "{od:od-calprotectin.code}" // Reference to the observation definition.
* criteria[=].param[+].name = "date"
* criteria[=].param[=].value = "ge2017-10-03"
* criteria[=].element[+] = "code"
* criteria[=].element[+] = "effective[x]"
* criteria[=].element[+] = "subject"
* postFilter[+].description = "A calprotectin measurement counts only when it falls within the 90 days up to and including the start of a scopie of the same patient. A date relation between two resources cannot be expressed in a FHIR search."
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

### 4.3 Opnemen in de dataset

Voeg de `id` toe aan `input/fsh/datasets/<dataset>.fsh`:

```fsh
* requirement[+] = "k363-calprotectin-before-scopie"
```

## 5. Genereer en controleer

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
- [ ] **Mapping 1** in het profiel bevat het nieuwe doelpad met de juiste toelichting.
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
