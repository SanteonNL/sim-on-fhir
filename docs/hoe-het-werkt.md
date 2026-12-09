# Hoe indicatoren en datasets in SIM on FHIR werken

Dit document legt uit hoe een indicator of dataset wordt vastgelegd en hoe daaruit automatisch een FHIR-export komt. Je hoeft geen code te lezen. Het is genoeg om te weten welk bestand je aanpast.

## In één alinea

Je beschrijft **wat je wilt weten** (een indicator, een dataset, een meting) in kleine tekstbestanden. Een script leidt daar drie dingen uit af: het **FHIR-model** (welke codes en velden zijn toegestaan), het **exportverzoek** (welke patiënten en welke gegevens worden opgehaald) en de **pagina's** die je in de IG ziet. Je past dus nooit een profiel of een zoekvraag met de hand aan: je past de definitie aan en laat het script de rest maken.

## De bouwstenen

| Bouwsteen | Wat het beschrijft | Waar je het vindt |
|---|---|---|
| **Meting** (ObservationDefinition) | Eén meting: de code, wat voor soort uitslag (getal of code), de eenheid, de toegestane antwoorden | generiek in `input/fsh/definitions/ObservationDefinitions.fsh`, van één dataset in `input/fsh/datasets/<dataset>/ObservationDefinitions.fsh` |
| **Data requirement** (bijvoorbeeld een indicator) | Welke gegevens een indicator of vragenlijst nodig heeft, als FHIR-zoekvragen | generiek in `input/fsh/definitions/DataRequirements.fsh`, van één dataset in `input/fsh/datasets/<dataset>/DataRequirements.fsh` |
| **Dataset** | Eén export per ziektebeeld: wie in de Group zit, welke data requirements erbij horen | `input/fsh/datasets/<dataset>/<dataset>.fsh` (één map per dataset) |
| **ValueSet** (lijst van codes) | Welke codes bij een Group, meting of antwoord horen | lokaal in `input/fsh/valuesets/`, of extern in ART-DECOR of op de NTS (zie hieronder) |
| **Lockfile externe definities** | Op welke versie elke externe ValueSet, vragenlijst en elk extern codestelsel is vastgepind. Het script vult hem zelf | `terminology-lock.json` (hoofdmap) |
| **FENIX-codestelsels** | De codestelsels die geen FHIR-server aanbiedt: NZa (dbc-pakket: DBC-diagnosen per specialisme, zorgtypen, zorgactiviteiten) en CIBG. FENIX maakt ze; deze repository bewaart een kopie | `terminology/fenix/<bron>/` (in git) |

De structuur van een indicator en een dataset (welke velden ze mogen hebben) staat in `input/fsh/definitions/DefinitionModels.fsh`. Daar hoef je normaal niets aan te veranderen.

**Generiek of van één dataset.** Wat maar één dataset gebruikt, staat in de map van die dataset. Wat meerdere datasets delen, staat in `input/fsh/definitions/`. Gebruikt een dataset iets uit de map van een andere dataset, dan werkt dat, maar het script geeft een waarschuwing: verplaats de definitie naar `input/fsh/definitions/`.

## Een indicator

Een indicator zegt niet "teller" of "noemer". Dat is bewust: die rol hoort bij de berekening achteraf. De indicator zegt alleen **welke gegevens nodig zijn**, als een lijst van zoekvragen op FHIR-resources.

Voorbeeld, K3.6.3 (calprotectine voor een scopie), ingekort:

```
Verrichting (Procedure):  code uit lijst 'scopie-verrichtingen', datum vanaf 2018
Meting (Observation):     code = calprotectine (LOINC 38445-3), datum vanaf 2018
Nabewerking:              alleen een meting die in de 90 dagen vóór de scopie valt
```

In het bestand staat dat als zoekparameters, zoals in FHIR zelf:

```
code:in   = {vs:local-verrichting-codes-nza}
code      = {od:od-calprotectin.code}
date      = ge2018-01-01
```

Wat tussen accolades staat, is een verwijzing die het script oplost:

| Schrijfwijze | Wordt |
|---|---|
| `{vs:<naam>}` | de web-URL van die ValueSet |
| `{od:<meting>.code}` | de code van die meting (`systeem\|code`) |
| `{od:<meting>.unit}` | de eenheid van die meting |
| `{today}`, `{today-18y}`, `{today-90d}` | de datum van de exportdag, met een verschuiving. De exporter vult de echte datum in. |

**Nabewerkingen** (`postFilter`) zijn dingen die FHIR niet kan zoeken: "alleen de laatste meting per patiënt" of "een meting binnen 90 dagen vóór een verrichting". Die staan als tekst bij de indicator, zodat iedereen ze kan lezen. Ze zitten niet in de exportvraag: ze worden toegepast nadat de gegevens zijn opgehaald, in de berekening.

## Een dataset

Een dataset is één export voor één ziektebeeld. Hij bestaat uit drie delen:

1. **Group**: wie zit erin. Elk criterium is een zoekvraag; een patiënt moet aan **alle** criteria voldoen. Voor IBD: 18 jaar of ouder, met een actief DBC-zorgtraject van zorgtype 11 of 21 vanaf 2018 en een IBD-specialisme-diagnose.
2. **Indicatoren**: de lijst van indicatoren waarvan de gegevens worden vrijgegeven.
3. **Extra gegevens** (`include`): gegevens die bij geen enkele indicator horen maar wel in de export moeten, zoals het Patient-model met een filter op geslacht.

## Wat eruit komt

Uit alle definities samen maakt het script:

```
definities  ──►  script  ──►  profielen        één per resourcetype, met alleen de toegestane codes en velden
                         ──►  Group            de patiënten van de dataset
                         ──►  Parameters       het exportverzoek: _type, _typeFilter, _elements
                         ──►  pagina's         overzicht en één pagina per dataset
                         ──►  menu             het uitklapmenu Datasets
```

- **Het model volgt de definities.** Een profiel staat alleen codes toe die een indicator of dataset vraagt, en sluit alle velden die niemand nodig heeft. Voeg je een indicator toe, dan verandert het profiel mee.
- **Eén lijst per resourcetype.** Losse codes uit een indicator, de codes van de metingen en de ValueSets uit ART-DECOR of NTS worden samengevoegd tot één gegenereerde lijst, bijvoorbeeld voor Observation. Die lijst is een resultaat en wordt niet met de hand onderhouden.
- **Eén profiel per resourcetype, niet per meting.** Wat bij welke meting hoort (getal of code, welke eenheid, welke antwoorden) wordt per meting als regel in dat profiel opgenomen, afgeleid uit de meting.
- **Zoekvragen worden samengevoegd.** Metingen die alleen in hun code verschillen worden één `_typeFilter` met een lijst van codes: `Observation?code=38445-3,228273003&date=ge2018-01-01`.

## ValueSets: lokaal, ART-DECOR of NTS

Waar een lijst woont, hangt af van wie hem beheert.

| Soort | Beheer in | Hoe je ernaar verwijst |
|---|---|---|
| Landelijke of gedeelde klinische lijsten | ART-DECOR | de canonical URL, zonder versie |
| Lijsten op basis van een SNOMED-zoekvraag, of op de NTS | NTS | de canonical URL |
| Twee of drie codes voor één doel | vast in de definitie | `code=systeem\|code,systeem\|code` |
| Eigen lijsten van dit project | `input/fsh/valuesets/` | `{vs:<naam>}` |

Een externe lijst hoef je nergens te registreren. De canonical URL is genoeg. Het script zoekt hem in deze volgorde:

1. **Lokaal**: in de FSH van deze repository of in een FHIR-package uit `sushi-config.yaml`.
2. **ART-DECOR**: een URL op `decor.nictiz.nl` is zelf het downloadadres, voor elk project.
3. **NTS**: ValueSets en codestelsels op de Nationale Terminologieserver.
4. **Vaste uitzondering**: UCUM wordt gecontroleerd op tx.fhir.org.

De eerste keer dat het script een URL tegenkomt, legt het de versie van dat moment vast in `terminology-lock.json`. Commit dat bestand. Daarna blijft die versie staan tot je `update` draait. Wat te downloaden is, komt in `input/resources/` (voor de IG) en `terminology-cache/`. Die staan niet in git: `fetch` haalt ze opnieuw op uit de lock, en kopieert de FENIX-codestelsels uit `terminology/fenix/` naar `input/resources/`.

**Antwoorden bij een meting** kunnen op twee manieren: als lijst bij de meting zelf (bijvoorbeeld uit ART-DECOR) of als `value-concept` in een indicator. Het script voegt beide samen tot één antwoordenlijst per meting.

## Codes controleren

Het script controleert elke code die je in een definitie gebruikt. Het gaat om de codes in zoekvragen, in metingen en in eigen ValueSets. Per code controleert het:

- of de code bestaat in het codestelsel;
- of de omschrijving (display) klopt. Een eerdere omschrijving van dezelfde code mag ook;
- of de code ergens in de periode van de zoekvraag geldig was (bijvoorbeeld `date=ge2018-01-01`). Is dat niet zo, dan geeft het script een waarschuwing: het filter vindt de code dan alleen als de bron hem nog gebruikt.

Een fout stopt het script. Laat je de display weg, dan vult het script de officiële omschrijving in.

**Vervallen codes zijn gewoon geldig.** We gebruiken de data secundair, en dus ook historisch. Een DOT uit 2019 kan een diagnosecode hebben die in 2021 is vervallen, en een oude SNOMED-meting een concept dat nu inactief is. Een code die ooit in het codestelsel heeft bestaan, is daarom geldig: vervallen of inactief geeft geen melding, en zo'n code blijft in de gegenereerde ValueSets staan. De FENIX-codestelsels (NZa, CIBG) bevatten daarvoor alle codes met hun ingangs- en einddatum, niet alleen de codes die nu geldig zijn.

Alles wordt eerst omgezet naar een **FHIR CodeSystem**. Daarna wordt alleen daartegen gecontroleerd. Het script zoekt per codestelsel de eerste bron die het heeft:

| Bron | Hoe het een FHIR CodeSystem wordt | Voorbeeld |
|---|---|---|
| Deze repository | een CodeSystem in de FSH telt automatisch mee | |
| FHIR-packages uit `sushi-config.yaml` | het script leest ze uit de lokale package-cache van SUSHI, in precies de versie die SUSHI gebruikt | `episode-of-care-status`, `v3-NullFlavor`, `observation-category` |
| FENIX (`terminology/fenix/`) | FENIX zet de bron om naar volledige CodeSystems, met ingangs- en afloopdatum per code en eerdere omschrijvingen. Een kopie staat in git, zodat CI ertegen controleert | NZa: DBC-diagnosen (één codestelsel per specialisme), zorgtypen, zorgactiviteiten; CIBG |
| ART-DECOR | het vastgepinde CodeSystem wordt gedownload, net als een ValueSet. ART-DECOR kan geen losse codes opzoeken | eigen Santeon-codelijsten |
| NTS (UCUM: tx.fhir.org) | het script zoekt elke nieuwe code één keer op (`$lookup`) en bewaart het antwoord als CodeSystem-fragment in `terminology-cache/` | SNOMED, LOINC, ICD-10, UCUM |

Een code of codestelsel dat geen enkele bron heeft, is altijd een fout. Kon het script een code niet controleren omdat de server niet antwoordde (of met `--offline`), dan is dat lokaal een waarschuwing ("not validated"). In CI (`--strict`, of de omgevingsvariabele `CI`) is ook dat een fout, en moet elke externe definitie al in `terminology-lock.json` staan. De IG toont de FENIX-codestelsels volledig (via `input/resources/`). Een DBC-specialisme in de URL dat FENIX niet kent (`urn:oid:...27.15.4.999`), is een fout; het script zoekt dat niet op de NTS. De OID's van de NZa-codestelsels zijn een aanname.

```
py -3 _syncDefinitions.py fetch               # alles uit terminology-lock.json ophalen, FENIX-codestelsels klaarzetten voor de IG
py -3 _generateFromDefinitions.py             # controleert de codes, pint nieuwe externe definities, genereert
py -3 _generateFromDefinitions.py --offline   # geen server vragen; alleen wat al gepind en gecachet is
py -3 _generateFromDefinitions.py --strict    # zoals CI: niet gecontroleerd = fout, de lock mag niet groeien
```

**Een nieuwe versie van NZa of CIBG** haal je via FENIX (in de map `fenix` naast deze repository):

```
go run ./cmd/fenix -config config/sim-on-fhir-package.yaml -cmd load nza       # en: load cibg
go run ./cmd/fenix -config config/sim-on-fhir-package.yaml -cmd conformance nza cibg
```

Draai daarna in deze repository `py -3 _syncDefinitions.py fenix`. Die kopieert de CodeSystems uit de laatste FENIX-run naar `terminology/fenix/`. Genereer opnieuw en commit `terminology/fenix/`. `py -3 _syncDefinitions.py show nza-dbc-diagnose-0318 colitis` toont de codes zoals het script ze controleert.

## Valuesetbeheer: codes in filters en gegenereerde bindingen

Elke code in een zoekfilter (data requirement, Group-requirement of `include` van een dataset) gaat langs vier niveaus.

| Niveau | Wat het script controleert | Voorbeeld van een fout |
|---|---|---|
| 1. Codestelsel | Bestaat de code? Staat er geen systeem bij (`gender=male`), dan leidt het script het systeem af uit de required binding van het element waarop de zoekparameter filtert. Kan dat niet, schrijf dan `systeem\|code` | `gender=maaale` |
| 2. Bovengrens | Valt de code binnen de required binding van het element in het SAN-profiel (`input/fsh/fhir/`), of anders in nl-core of FHIR R4? Heeft het element een totaal-ValueSet (niveau 3), dan kijkt de toets langs het SAN-profiel naar nl-core of FHIR R4: anders zou de lijst zichzelf toetsen. Een geketend filter (`condition:Condition.code`) telt voor het doelelement. Een ValueSet die niet lokaal uit te klappen is, wordt gevraagd met `$validate-code` (cache: `terminology-cache/validate-code.json`) | EpisodeOfCare `status=planned`: bestaat, maar zit niet in `SanEpisodeOfCareStatus` |
| 3. Totaal | Alleen voor de elementen in `input/fsh/definitions/valueset-bindings.yaml`: één ValueSet over alle definities heen (`input/fsh/valuesets/San<Resource><Element>.fsh`, bijvoorbeeld `SanEpisodeOfCareType`), met een required binding in het SAN-profiel. Die bindingsregel schrijf je één keer met de hand; ontbreekt hij, dan geeft het script de regel die je moet toevoegen | |
| 4. Dataset | Voor dezelfde elementen: per dataset een ValueSet met alle codes waarop de dataset filtert, met een required binding in het datasetprofiel. Altijd een deel van de totaal-ValueSet | |

**Een code die ontbreekt.** Valt een filtercode buiten de required binding, dan hangt het gevolg af van wie de ValueSet beheert:

| De binding is... | Gevolg |
|---|---|
| een eigen ValueSet van dit project (bijvoorbeeld `SanEpisodeOfCareStatus`) | het script vraagt: *Add it to ValueSet ...? [j]a / [n]ee / [a]lle / [s]top*. Bij ja schrijft het de code met display in die ValueSet |
| `ObservationCodesSan` (de codes van alle metingen) | de Observation-code heeft geen meting. Het script vraagt of het een meting moet aanmaken. Bij ja komt er een ObservationDefinition met de code in de map van de dataset die hem gebruikt (bij meer datasets: `input/fsh/definitions/`). Vul daarna de regels met `[INVULLEN]` aan (category, permittedDataType, eenheid of antwoorden) |
| een externe ValueSet (ART-DECOR, NTS, FHIR-package) | een fout. Die lijst kun je hier niet aanpassen |

Na een toevoeging compileert en genereert het script opnieuw. Zonder terminal of met `--no-input` vraagt het niets en geeft het een waarschuwing. In CI (`--strict`) is het een fout. Zeg je nee, dan blijft het een fout.

Een binding kan alleen smaller worden dan die van het profiel erboven. Een datasetprofiel kan dus geen codes toevoegen aan `Patient.gender`, maar wel beperken tot `male` en `female`.

**Welke codes in de gegenereerde ValueSet komen.** De codes uit de data requirements van de dataset (ook de geërfde), uit de eigen `include`s en uit de Group-requirement. `code:below` wordt "deze code en alles eronder" (`is-a`), `code:in` en `{vs:...}` worden de hele ValueSet en `{od:...code}` de code van de meting.

**Wanneer er geen ValueSet komt.** Het element houdt dan de binding van het SAN-profiel:

- de dataset filtert niet op het element;
- een criterium exporteert de resource zonder op het element te filteren, of filtert met `:not`, `:not-in` of `:above` (waarschuwing). Dan mag elke code mee;
- de dataset exporteert het element niet (waarschuwing).

Een Group-code telt dus alleen mee als de dataset die resource ook exporteert, en alleen als elk exporterend criterium op het element filtert. Een selectiefilter bepaalt dan ook mede wat de export mag bevatten.

**De totaal-ValueSet (niveau 3).** Alle codes waarop een definitie filtert voor het element: data requirements, Group-requirements en `include`s, ook geketende filters (`condition:Condition.code` telt voor `Condition.code`), en ook van definities die (nog) geen dataset gebruikt. Zo komen de DBC-diagnosen uit de Group van sb-ibd en de ICD-10-codes uit de Group van sb-cva samen in `SanConditionCode`. Het Group-filter zelf blijft de codes opsommen: een dataset gebruikt bijna nooit de hele lijst.

- **Een eigen lijst gaat voor.** Bindt het SAN-profiel het element al aan een eigen ValueSet (`EpisodeOfCare.status` aan `SanEpisodeOfCareStatus`, `Observation.code` aan `ObservationCodesSan`), dan komt er geen totaal-ValueSet en geldt de toevoegvraag hierboven.
- **De binding is required.** Bron-data met een code die geen definitie gebruikt, is ongeldig tegen het SAN-profiel. Exporteert een criterium de resource zonder op het element te filteren, dan waarschuwt het script daarvoor.
- **Een resource zonder datasetprofiel** (EpisodeOfCare) kan in de yaml; die krijgt alleen de totaal-ValueSet.
- **Een element uit de yaml halen:** haal ook de bindingsregel uit het SAN-profiel weg. Zolang die er staat, laat het script het bestand staan (met een waarschuwing).

Een element toevoegen aan het beheer:

```yaml
Patient:
  - gender
```

Bij de eerste run schrijft het script `SanPatientGender.fsh` en stopt het met de regel die in het SAN-profiel moet, hier `* gender from SanPatientGender (required)` in `input/fsh/fhir/PatientSan.fsh`. Zet die erin en draai opnieuw.

## Wat je doet bij...

**Een nieuwe indicator.** Voeg in `datasets/<naam>/DataRequirements.fsh` een data requirement toe met zijn zoekvragen. Noem hem in `datasets/<naam>/<naam>.fsh` onder `requirement`. Draai het script.

**Een nieuwe meting.** Voeg in `datasets/<naam>/ObservationDefinitions.fsh` een meting toe (code, soort uitslag, eenheid of antwoordenlijst). Gebruik hem in een indicator met zijn code en omschrijving (`coding[+] = $LOINC#... "..."`): de generator herkent de meting aan die code. Een meting die in geen enkele indicator staat, komt niet in het model.

**Een nieuwe dataset.** Maak een map `input/fsh/datasets/<naam>/` met `<naam>.fsh` (Group en data requirements) en zo nodig `DataRequirements.fsh` en `ObservationDefinitions.fsh`. Zet de nieuwe pagina onder `datasets.md` in `sushi-config.yaml`. Het menu vult het script zelf.

**Een externe ValueSet of vragenlijst.** Schrijf de canonical URL in de definitie, zonder versie (bijvoorbeeld `code:in=http://decor.nictiz.nl/fhir/ValueSet/<oid>` of `questionnaire=http://decor.nictiz.nl/fhir/Questionnaire/<oid>`). Draai het script: het pint de versie in `terminology-lock.json`. Commit de lock.

Controleer later of de versie nog klopt:

```
py -3 _syncDefinitions.py check      # meldt wat verouderd is
py -3 _syncDefinitions.py update     # zet verouderde lijsten op de nieuwste versie (of: update <url>)
```

Voor de NTS zijn `NTS_USERNAME` en `NTS_PASSWORD` nodig, als omgevingsvariabele of in een lokaal `.env`-bestand in de hoofdmap. Dat bestand staat in `.gitignore` en komt dus niet in de repository. In GitHub Actions komen ze uit de repository-secrets met dezelfde namen.

**Alles opnieuw genereren en bouwen:**

```
py -3 _generateFromDefinitions.py     # schrijft input/fsh/generated/ en de pagina's
sushi .                               # controleert de FSH
_genonce.bat                          # bouwt de IG (duurt ongeveer zeven minuten)
```

Wat het script schrijft (`input/fsh/generated/`, `datasets.md`, `<dataset>.md`) pas je nooit met de hand aan: de volgende keer wordt het overschreven. Met `py -3 _generateFromDefinitions.py --today 2026-10-06` zie je alle zoekvragen met de datums al ingevuld.

## Hoe een export daarna verloopt

De export is een reeks gewone FHIR-aanroepen, na elkaar:

1. De Group aanmaken (`PUT [base]/Group/sb-ibd-group`).
2. Wachten tot de Group bestaat.
3. De export starten op die Group (`POST [base]/Group/sb-ibd-group/$export`), met de gegenereerde Parameters als body.
4. Wachten tot de export klaar is.
5. De bestanden ophalen.

Dat kan niet in één Bundle: de export loopt asynchroon. FENIX kan de reeks wel achter één aanroep van zichzelf verbergen. Wie de reeks gebruikt, vult eerst de datums (`{today-18y}`) in.

## Wat het systeem niet doet

- **Relaties tussen gegevens** ("binnen 90 dagen vóór de scopie") en **"laatste per patiënt"** staan als tekst bij de indicator en worden in de berekening toegepast, niet in de export.
- **De rol van een criterium** (teller, noemer) staat niet in de definitie.
- **De-identificatie** hoort bij de export, maar staat in een eigen regelset, zie de pagina De-identification. Elk veld in `_elements` en elke zoekfilter in `_typeFilter` moet door die regels gedekt zijn.
- **Antwoorden uit een lijst die niet te downloaden is** (een SNOMED-zoekvraag) worden pas door de terminologieserver gecontroleerd als gegevens worden gevalideerd.

## Woordenlijst

| Term | Betekenis |
|---|---|
| **Profiel** | Een beperking op een FHIR-resource: welke velden en codes zijn toegestaan |
| **ValueSet** | Een lijst van toegestane codes |
| **Group** | De groep patiënten waarvoor een dataset wordt opgehaald, en de FHIR-resource waarin die staat |
| **Parameters** | De FHIR-resource met het exportverzoek |
| **`_typeFilter`** | Een zoekvraag die bepaalt welke records worden opgehaald |
| **`_elements`** | De lijst van velden die worden vrijgegeven |
| **ART-DECOR** | Het systeem waarin landelijke en gedeelde codelijsten worden beheerd |
| **NTS** | De Nationale Terminologieserver van Nictiz |
