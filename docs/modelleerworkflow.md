# Modelleerworkflow SIM-on-FHIR

Gebruik deze werkwijze om een SIM Logical Model of Santeon FHIR-profiel aan
te passen of toe te voegen. `SIMPatient.fsh` en `PatientSan.fsh` zijn de
referentievoorbeelden voor de opbouw.

## 1. Bepaal de scope

Werk bij een nieuwe of gewijzigde indicator in deze volgorde:

1. **Indicator afbakenen.** Leg de populatie, de periode en eventuele
   relaties tussen gegevens vast, zoals de termijn tussen een meting en
   een verrichting.
2. **Benodigde SIM-elementen bepalen.** Bepaal welke SIM-elementen en
   relaties de indicator nodig heeft en bundel ze per bouwblok. Controleer
   eerst of je een bestaand bouwblok kunt uitbreiden.
3. **FHIR-mappings controleren.** Controleer per element of Mapping 3 van
   het Logical Model het FHIR-doelpad vastlegt dat de indicator nodig heeft.
   Werk zo nodig het Logical Model of profiel bij volgens stap 2 en 3.

## 2. Pas het Logical Model aan

Werk in `input/fsh/sim/`. Leg per element de betekenis, cardinaliteit, het
datatype en de eventuele terminologiebinding vast. Onderhoud de mappings in
deze volgorde.

| Mapping | Wat leg je vast? |
|---|---|
| 1. SIM CSV | Uit welk SIM-attribuut het element komt. |
| 2. Nictiz GBB | De semantische vergelijking met het GBB-afsprakenmodel en de gebruikte referentieversie. Gebruik `Equivalent` als de beoordeling equivalentie vaststelt. Gebruik 🟡 met een korte uitleg bij een verschil of open beoordeling. |
| 3. Santeon FHIR | Het FHIR-doelpad per SIM-element en de benodigde conversie of invulafspraak, met een conversielabel. Verwijs voor concrete vertaaltabellen naar de beheerde ETL- of transformatiespecificatie. |

Gebruik een specifiek doelpad als de aanleverafspraak een specifiek type
kiest, bijvoorbeeld `Observation.effectiveDateTime`. Als een mapping nog
ontbreekt, licht dan kort toe waarom.

### Conversielabels in Mapping 3

Begin elke toelichting met één label, gevolgd door een dubbele punt.
Gebruik het eerste toepasselijke label uit de tabel. De generator neemt de
toelichting letterlijk over in Mapping 1 van het FHIR-profiel.

| Label | Gebruik als | Leg vast |
|---|---|---|
| `Afleiding` | De FHIR-waarde wordt berekend, afgeleid of volgens afspraak vast ingevuld. | De brongegevens en de reken- of beslisregel, of de afgesproken vaste waarde. |
| `Structuurconversie` | Elementen of records worden samengevoegd, opgesplitst of gegroepeerd, een identificatienummer wordt een `Reference`, of een voorwaarde bepaalt het doelpad. | Hoe de structuur wordt opgebouwd, welke sleutel de referentie bepaalt of welk doelpad per voorwaarde geldt. |
| `Terminologieconversie` | Codes worden vertaald naar een ander codesysteem of een andere ValueSet. | De bron- en doelterminologie en de vertaalregel. Verwijs bij een vertaaltabel naar de beheerde ConceptMap of transformatiespecificatie. |
| `Datatypeconversie` | De waarde blijft gelijk en het datatype verandert. | Het bron- en doeldatatype en wat er met de precisie gebeurt. |
| `Direct` | Eén SIM-waarde vult ongewijzigd één FHIR-element. Ook een andere naam, een vast gekozen type of een genest doelpad kan `Direct` zijn. | Het overgenomen datatype en eventuele voorwaarden. |

Vermeld na de hoofdomzetting achtereenvolgens eventuele aanvullende
omzettingen, voorwaarden, de-identificatie en open punten. Scheid ze met
een puntkomma. Verwijs voor de-identificatie naar de specificatie. Kies het
label op basis van de hoofdomzetting. Leg open punten ook vast met
`// TODO:` in de statussectie.

Voor `SIMContact.BeginDatumTijd` → `Encounter.period.start` luidt de
toelichting bijvoorbeeld:

`Structuurconversie: BeginDatumTijd en EindDatumTijd vormen samen de FHIR Period; dateshift volgens de transformatiespecificatie.`

## 3. Pas het FHIR-profiel aan

Werk in `input/fsh/fhir/`. Gebruik bij een nieuw profiel het toepasselijke
Nictiz nl-core-profiel als parent waar dat past. Gebruik anders de passende
FHIR R4-basisresource.

Voeg alleen een profielregel toe voor een afgesproken FHIR-eis die de parent
nog niet afdekt. Denk aan cardinaliteit, toegestane datatypes,
terminologiebindingen of referentiedoelen. Voeg Must Support toe als daar een
concrete ondersteuningseis voor is afgesproken.

Leg vast hoe de ETL het veld vult en welk specifiek FHIR-doelpad wordt
gebruikt in Mapping 3 van het Logical Model. De generator neemt het doelpad
over in Mapping 1 van het profiel. Voeg alleen een profielregel voor het
datatype toe als het profiel ook moet afdwingen welke typen het accepteert.

| Volgorde in het profiel | Wat leg je vast? |
|---|---|
| Profieldefinitie | Parent, scopecomment en eventuele aanvullende profielregels. |
| Mapping 1 | De gegenereerde SIM-herkomstmapping. Onderhoud bronpaden en conversietoelichtingen in Mapping 3 van het Logical Model. |
| Mapping 2 | De handmatige technische vergelijking met het passende Nictiz nl-core-profiel, inclusief referentieversie. Gebruik `Equivalent` na een afgeronde vergelijking zonder relevant verschil. Gebruik 🟡 met een korte uitleg bij een verschil of open beoordeling. Ontbreekt de vergelijking, vermeld dan kort waarom. |
| Status en openstaande controles | Eén `// Status:` per bestand en concrete `// TODO:`-regels bij open punten. |

Neem bij een nieuw profiel met een SIM-herkomstmapping de onderstaande
markeringen op vóór Mapping 2. De generator vult het blok.

```fsh
// BEGIN GENERATED SIM MAPPING
// END GENERATED SIM MAPPING
```

Leg een TODO vast waar de vraag wordt opgelost. Een vraag over de
ETL-invulling hoort bij het Logical Model. Een vraag over een
FHIR-beperking of technische delta hoort bij het profiel.

## 4. Genereer en valideer

Draai vanuit de root van de repo de generator en SUSHI.

```powershell
py -3 _generateFromDefinitions.py
sushi .
```

Gebruik `python3 _generateFromDefinitions.py` als je met `python3` werkt.

1. **Controleer de diff.** Mapping 1 staat in het profielbestand tussen
   de markeringen. Controleer of de generator de verwachte doelpaden en
   toelichtingen heeft overgenomen. Beoordeel waarschuwingen en
   overgeslagen mappings.
2. **Bouw de IG.** Gebruik het buildcommando uit de README:

   ```powershell
   py -3 _buildIG.py            # with terminology server
   py -3 _buildIG.py --no-tx    # without (faster, fewer checks)
   ```

   Controleer de gewijzigde modellen, profielen en mappings in de IG
   en beoordeel nieuwe QA-meldingen.
3. **Controleer de dataset bij een nieuwe of gewijzigde indicator.**
   Controleer of de betrokken bouwblokken de benodigde gegevens leveren
   en of de exportselectie deze gegevens meeneemt. Zie stap 5.
4. **Werk de // Status: en eventuele // TODO:-regels bij** in het Logical Model en het FHIR-profiel op basis van de uitgevoerde controles.

## 5. Van indicator naar export

De KPI- en datasetdefinities bepalen welke FHIR-gegevens de export
opvraagt. Zie [Hoe het werkt](hoe-het-werkt.md) voor de uitwerking van
de KPI, dataset en export.

Als de indicator is afgebakend en de SIM-elementen en FHIR-mappings zijn
gecontroleerd, werk je in deze volgorde:

1. **Databehoefte bepalen in `DataRequirements.fsh`.** Leg per resourcetype vast welke
   records de FHIR-zoekvraag moet selecteren en welke velden de export
   moet leveren. Beschrijf eventuele nabewerking in `postFilter`.
2. **Meettype en ValueSets koppelen.** Verwijs voor de meetcode naar de
   passende `ObservationDefinition` met `{od:<meting>.code}`. Verwijs
   waar nodig naar een ValueSet voor selectiecodes of gecodeerde
   antwoordwaarden met `{vs:<naam>}`. Voeg een ontbrekende definitie toe
   als de KPI die nodig heeft.
3. **KPI opnemen in de dataset.** Neem de indicator op onder `requirement` in
   `input/fsh/datasets/<naam>.fsh`.
4. **Gegenereerde exportdefinitie controleren.** Draai de generator en
   SUSHI zoals beschreven in stap 4. Controleer in
   `input/fsh/generated/Exports.fsh` de `Group` voor het cohort en de
   `Parameters` voor de resourcetypen (`_type`), recordselectie
   (`_typeFilter`) en velden (`_elements`). Hoe de export met deze
   `Parameters` tegen een FHIR-server wordt getest, is te verifiëren.

### Voorbeeld K3.6.3

| Onderdeel | Taak bij K3.6.3 |
|---|---|
| `ObservationDefinition` `od-calprotectin` | Beschrijft het meettype calprotectine, met LOINC-code `38445-3` en een numerieke uitslag. |
| `DataRequirements.fsh` (`criteria`) | Vraagt scopieën uit en calprotectinemetingen op. Controleer de selectie en datumfilters in de gegenereerde exportdefinitie. |
| `postFilter` | Beschrijft de beoogde relatie tussen de calprotectinemeting en de scopie van dezelfde patiënt binnen het 90-dagenvenster. |
| Berekening | Past de 90-dagenregel toe op de geëxporteerde gegevens. |