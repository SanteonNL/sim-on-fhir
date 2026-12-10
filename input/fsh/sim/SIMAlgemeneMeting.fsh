Logical: SIMAlgemeneMeting
Parent: Base
Id: SIMAlgemeneMeting
Title: "Algemene meting (model)"
Description: "Generiek logisch model voor een algemene meting binnen het Santeon Informatiemodel."

// IBD-scope
* MetingID 1..1 Identifier "Uniek ID (key) binnen patiënt per meting"
* Patient 1..1 Reference(SIMPatient) "Patiënt op wie de meting betrekking heeft"
* MetingNaam 1..1 CodeableConcept "Type of naam van de meting"
* MetingNaam from ObservationCodesSan (required)
* MetingDatumTijd 0..1 dateTime "Datum en eventueel tijd die het dichtst ligt bij het daadwerkelijke meetmoment of de observatie"
* UitslagWaarde 0..1 Quantity "Numerieke uitslag van de meting, met eenheid (UCUM) en eventueel een vergelijkingsoperator"
* UitslagBereik 0..1 Range "Uitslag als bereik: een ondergrens en/of een bovengrens, beide inclusief"
* UitslagCode 0..1 CodeableConcept "Gecodeerde uitslag van de meting"
* UitslagCode ^definition = "Welke ValueSet van toepassing is op UitslagCode wordt bepaald door MetingNaam. De bijbehorende terminologierelaties worden beheerd in ObservationDefinition."
* UitslagDatumTijd 0..1 dateTime "Datum en eventueel tijd als antwoord op een vraag, bijvoorbeeld: sinds wanneer rookt u? Een vage datumtijd (alleen jaar of datum) is niet wenselijk maar wel toegestaan."
* Meetmethode 0..1 CodeableConcept "Methode waarmee de meting is uitgevoerd"
// Een meting heeft maximaal één uitslagtype. FHIR: Observation.value[x] met Quantity, Range, CodeableConcept of dateTime.

// Validatie van toegestane uitslagtypen en ValueSets per MetingNaam wordt uitgewerkt met ObservationDefinition en de SIM-terminologierelaties.



// ============================================
// MAPPING 1: Herkomst - SIM CSV
// ============================================

Mapping: SIMAlgemeneMetingFromSIMCSV
Id: SIMAlgemeneMetingFromSIMCSV
Title: "SIM CSV"
Description: "Herleidbaarheid van SIMAlgemeneMeting-elementen naar de oorspronkelijke SIM CSV-attributen."
Source: SIMAlgemeneMeting
Target: "urn:santeon:sim:csv"

// IBD-scope
* MetingID.value -> "AlgemeneMeting;MetingID"
* Patient -> "AlgemeneMeting;Identificatienummer"
* MetingNaam.coding.system -> "AlgemeneMeting;MetingNaamCodeSysteem"
* MetingNaam.coding.code -> "AlgemeneMeting;MetingNaamCode"
* MetingNaam.coding.display -> "AlgemeneMeting;MetingNaamOmschrijving"
* MetingDatumTijd -> "AlgemeneMeting;MetingDatumTijd"
* UitslagWaarde.value -> "AlgemeneMeting;UitslagWaarde"
* UitslagWaarde.system -> "AlgemeneMeting;UitslagWaardeEenheidSysteem"
* UitslagWaarde.code -> "AlgemeneMeting;UitslagWaardeEenheid"
* UitslagWaarde.comparator -> "AlgemeneMeting;UitslagWaardeOperator"
* UitslagBereik.low.value -> "AlgemeneMeting;ObservationValueRangeLow"
* UitslagBereik.low.unit -> "AlgemeneMeting;ObservationValueRangeLowUnit"
* UitslagBereik.low.system -> "AlgemeneMeting;ObservationValueRangeLowSystem"
* UitslagBereik.low.code -> "AlgemeneMeting;ObservationValueRangeLowCode"
* UitslagBereik.high.value -> "AlgemeneMeting;ObservationValueRangeHigh"
* UitslagBereik.high.unit -> "AlgemeneMeting;ObservationValueRangeHighUnit"
* UitslagBereik.high.system -> "AlgemeneMeting;ObservationValueRangeHighSystem"
* UitslagBereik.high.code -> "AlgemeneMeting;ObservationValueRangeHighCode"
* UitslagCode.coding.system -> "AlgemeneMeting;UitslagCodeSysteem"
* UitslagCode.coding.code -> "AlgemeneMeting;UitslagCode"
* UitslagCode.coding.display -> "AlgemeneMeting;UitslagCodeOmschrijving"
* UitslagDatumTijd -> "AlgemeneMeting;UitslagDatumTijd"
* Meetmethode.coding.system -> "AlgemeneMeting;MeetmethodeCodeSysteem"
* Meetmethode.coding.code -> "AlgemeneMeting;MeetmethodeCode"
* Meetmethode.coding.display -> "AlgemeneMeting;MeetmethodeOmschrijving"


// ============================================
// MAPPING 2: Semantische delta-analyse - SIMAlgemeneMeting naar Nictiz GBB-afsprakenmodel
// ============================================

// Geen mapping: Nictiz GBB (referentieversie 1.0.0-alpha.2) bevat geen
// overeenkomstig afsprakenmodel voor een generieke meting (Observation).
// Ook in 1.0.0-alpha.1 was dit niet beschikbaar.


// ============================================
// MAPPING 3: Technische vertaling, harmonisatie en conversie - SIMAlgemeneMeting naar ObservationSan
// De omgekeerde mapping (ObservationSan naar SIMAlgemeneMeting) wordt automatisch gegenereerd.
// ============================================

Mapping: SIMAlgemeneMetingToFHIR
Id: SIMAlgemeneMetingToFHIR
Title: "FHIR-mapping naar ObservationSan"
Description: "Mapping van SIMAlgemeneMeting-elementen naar het Santeon FHIR-profiel ObservationSan, inclusief harmonisatie met FHIR-standaarden en toelichting op benodigde conversies van gegevens uit SIM-CSV."
Source: SIMAlgemeneMeting
Target: "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/observation-san"

// IBD-scope
* MetingID -> "Observation.identifier" "Afleiding: de waarde uit de SIM-CSV-kolom MetingID wordt na hashing vastgelegd in Identifier.value."
* Patient -> "Observation.subject" "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV wordt gebruikt voor de verwijzing naar de patiënt."
* MetingNaam -> "Observation.code" "Structuurconversie: codesysteem, code en omschrijving uit de SIM-CSV vormen samen een Coding binnen Observation.code."
* MetingDatumTijd -> "Observation.effectiveDateTime" "Direct: het meetmoment wordt met de beschikbare precisie overgenomen."
* UitslagWaarde -> "Observation.valueQuantity" "Structuurconversie: de numerieke waarde, eenheidscode, het eenhedensysteem en de eventuele vergelijkingsoperator worden samengevoegd tot een Quantity."
* UitslagBereik -> "Observation.valueRange" "Structuurconversie: de SIM-CSV velden voor de ondergrens en bovengrens worden ondergebracht in Range.low en Range.high."
* UitslagCode -> "Observation.valueCodeableConcept" "Structuurconversie: codesysteem, code en omschrijving van de uitslag vormen samen een Coding binnen Observation.valueCodeableConcept."
* UitslagDatumTijd -> "Observation.valueDateTime" "Direct: de datum en eventuele tijd van de uitslag worden met de beschikbare precisie overgenomen."
* Meetmethode -> "Observation.method" "Structuurconversie: codesysteem, code en omschrijving van de meetmethode vormen samen een Coding binnen Observation.method."

// ============================================
// Status en openstaande controles
// ============================================

// Status: Ready for validation
// TODO: Observation.status is verplicht in FHIR R4 maar ontbreekt in de SIM-bron; herkomst of gevalideerde afleidingsregel vaststellen.
// TODO: Selectie van maximaal één Observation.value[x] per meting uitwerken.
// TODO: Toegestane uitslagtypen en ValueSets per MetingNaam uitwerken met ObservationDefinition en de SIM-terminologierelaties.
// TODO: Meetmethode: codeersysteem en ValueSet controleren.
// TODO: Vaststellen welk systeem MetingNaamCodeSysteem bevat voor LOINC-codes zoals 38445-3. De system_default
//   van Santeon_MetingNaamCodelijst is https://santeon.nl/sct; K3.6.3 zoekt op http://loinc.org|38445-3.
//   Is het bronsysteem niet http://loinc.org, dan moet Mapping 3 het omzetten, anders vindt de export geen metingen.
// TODO: GBB-delta-analyse uitvoeren zodra Nictiz een passend generiek Observation/Measurement-afsprakenmodel publiceert.
