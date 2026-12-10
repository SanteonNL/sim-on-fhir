Logical: SIMDBC
Parent: Base
Id: SIMDBC
Title: "DBC/Zorgtraject (model)"
Description: "Generiek logisch model voor een DBC binnen het Santeon Informatiemodel."
Characteristics: #can-be-target

// IBD-scope
* Patient 1..1 Reference(SIMPatient) "Patiënt op wie de DBC betrekking heeft"
* SubtrajectNummer 0..1 Identifier "Identificatienummer van het DBC-subtraject, uniek binnen de patiënt"
* Diagnose 0..1 CodeableConcept "Diagnose behorend bij de DBC"
* SpecialismeDiagnose 0..1 CodeableConcept "Specialisme en diagnose behorend bij de DBC"
* ZorgType 0..1 CodeableConcept "Zorgtype van de DBC"
* ZorgProduct 0..1 CodeableConcept "Zorgproduct van de DBC"
* Gevuld 0..1 boolean "Geeft aan of de DBC verrichtingen bevat"
* Geldig 0..1 boolean "Geeft aan of het DBC-subtraject administratief geldig is."

* OpeningsDatum 0..1 date "Openingsdatum van de DBC"
* SluitingsDatum 0..1 date "Sluitingsdatum van de DBC"
* UitvoerderSpecialisme 0..1 Coding "Specialisme van de uitvoerder"

// Buiten IBD-scope - nog niet meegenomen
// * ZorgtrajectNummer 0..1 Identifier "Identificatienummer van het zorgtraject"
// * Verwijzer 0..1 CodeableConcept "Oorsprong van de verwijzing"

// Terminologie
// Nog geen actieve bindingen. Te beoordelen:
// Diagnose: coderingssysteem uit SIM-CSV vaststellen.
// ZorgType: ZorgTypeCode.
// ZorgProduct: ZorgProductCode.
// UitvoerderSpecialisme: SpecialismeAGBCodelijst.
// Verwijzer: bijbehorende ValueSet controleren.



// ============================================
// MAPPING 1: Herkomst - SIM CSV
// ============================================

Mapping: SIMDBCFromSIMCSV
Id: SIMDBCFromSIMCSV
Title: "SIM CSV"
Description: "Herleidbaarheid van SIMDBC-elementen naar de oorspronkelijke SIM CSV-attributen."
Source: SIMDBC
Target: "urn:santeon:sim:csv"

// IBD-scope
* Patient -> "DBC;Identificatienummer"
* SubtrajectNummer.value -> "DBC;SubtrajectNr"
* Diagnose.coding.code -> "DBC;DiagnoseCode"
* Diagnose.coding.display -> "DBC;DiagnoseOmschrijving"
* SpecialismeDiagnose.coding.system -> "DBC;SpecialismeDiagnoseSysteem"
* SpecialismeDiagnose.coding.code -> "DBC;SpecialismeDiagnoseCode"
* SpecialismeDiagnose.coding.display -> "DBC;SpecialismeDiagnoseOmschrijving"
* ZorgType.coding.system -> "DBC;ZorgTypeCodeSysteem"
* ZorgType.coding.code -> "DBC;ZorgTypeCode"
* ZorgType.coding.display -> "DBC;ZorgTypeOmschrijving"
* ZorgProduct.coding.system -> "DBC;ZorgProductCodeSysteem"
* ZorgProduct.coding.code -> "DBC;ZorgProductCode"
* ZorgProduct.coding.display -> "DBC;ZorgProductOmschrijving"
* Gevuld -> "DBC;DBCgevuld"
* Geldig -> "DBC;DBCgeldig" "(niet vervallen; HIX: VERVALLEN = 0)"
* OpeningsDatum -> "DBC;DBCOpeningsDatum"
* SluitingsDatum -> "DBC;DBCSluitingsDatum"
* UitvoerderSpecialisme.system -> "DBC;Uitvoerder_SpecialismeSysteem"
* UitvoerderSpecialisme.code -> "DBC;Uitvoerder_Specialisme"

// Buiten IBD-scope - nog niet meegenomen
// * ZorgtrajectNummer.value -> "DBC;ZorgtrajectNr"
// * Verwijzer.coding.system -> "DBC;DBCverwijzerCodeSysteem"
// * Verwijzer.coding.code -> "DBC;DBCverwijzerCode"
// * Verwijzer.coding.display -> "DBC;DBCverwijzerCodeOmschrijving"


// ============================================
// MAPPING 2: Semantische delta-analyse - SIMDBC naar Nictiz GBB-afsprakenmodel
// ============================================

// Geen mapping: Nictiz GBB (referentieversie 1.0.0-alpha.2) bevat geen
// overeenkomstig afsprakenmodel voor een DBC of zorgepisode (EpisodeOfCare).
// Ook in 1.0.0-alpha.1 was dit niet beschikbaar.
// GBB bevat wel LogicalModelCondition; een vergelijking van Diagnose met dat
// model is nog niet uitgevoerd (zie Status en openstaande controles).


// ============================================
// MAPPING 3: Technische vertaling, harmonisatie en conversie - SIMDBC naar EpisodeOfCareSan
// De omgekeerde mapping (EpisodeOfCareSan naar SIMDBC) wordt automatisch gegenereerd.
// ============================================

Mapping: SIMDBCToFHIR
Id: SIMDBCToFHIR
Title: "FHIR-mapping naar EpisodeOfCareSan"
Description: "Mapping van SIMDBC-elementen naar het Santeon FHIR-profiel EpisodeOfCareSan, inclusief harmonisatie met FHIR-standaarden en toelichting op benodigde conversies van gegevens uit SIM-CSV."
Source: SIMDBC
Target: "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/episodeOfCare-san"

// IBD-scope
* Patient -> "EpisodeOfCare.patient" "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV-kolom Identificatienummer wordt gebruikt voor de verwijzing naar de patiënt op wie de DBC betrekking heeft."
* SubtrajectNummer -> "EpisodeOfCare.identifier" "Als één EpisodeOfCare één DBC-subtraject representeert, is de SIM-CSV-kolom SubtrajectNr de bron voor Identifier.value. De hashing en de samenstelling van de sleutel worden gevalideerd tegen de ETL-specificatie."
* ZorgType -> "EpisodeOfCare.type" "Structuurconversie: de codevelden voor het zorgtype uit de SIM-CSV vormen samen een Coding binnen EpisodeOfCare.type, mits het DBC-zorgtype de zorgepisode inhoudelijk classificeert."
* OpeningsDatum -> "EpisodeOfCare.period.start" "Structuurconversie: als de DBC-openingsdatum het begin van de zorgepisode aangeeft, wordt OpeningsDatum (date) vastgelegd in period.start (dateTime) met behoud van datumprecisie."
* SluitingsDatum -> "EpisodeOfCare.period.end" "Structuurconversie: als de DBC-sluitingsdatum het einde van de zorgepisode aangeeft, wordt SluitingsDatum (date) vastgelegd in period.end (dateTime) met behoud van datumprecisie."
// Status: afgeleid uit Geldig en SluitingsDatum (verplicht in FHIR R4).
// Nodig voor cohorten die alleen geldige DOT's selecteren (bijv. sb-ibd: VERVALLEN = 0).
* Geldig -> "EpisodeOfCare.status" "Afleiding nog te valideren: Geldig beschrijft de administratieve geldigheid van het DBC-subtraject. Vaststellen of Geldig en SluitingsDatum samen voldoende informatie geven om de status van de zorgepisode te bepalen."


// ============================================
// Status en openstaande controles
// ============================================

// Status: In progress
// TODO: EpisodeOfCare.status is verplicht in FHIR R4; niet rechtstreeks afleiden uit DBCgeldig.
// TODO: Diagnose en SpecialismeDiagnose kunnen via ConditionSan.code worden gerepresenteerd wanneer de codering daadwerkelijk een klinische diagnose beschrijft;
//   EpisodeOfCare.diagnosis.condition verwijst dan naar deze ConditionSan. Nog bepalen:
//   - of Diagnose of SpecialismeDiagnose de klinische diagnose representeert;
//   - hoe de ConditionSan wordt geïdentificeerd of aangemaakt;
//   - hoe de specialismecontext behouden blijft;
//   - dat Condition.subject en EpisodeOfCare.patient naar dezelfde patiënt verwijzen.
// TODO: ZorgtrajectNummer (buiten IBD-scope): relatie tussen zorgtraject en DBC-subtraject uitwerken voordat een FHIR-mapping wordt gekozen.
// TODO: ZorgProduct, Gevuld, Geldig, UitvoerderSpecialisme en Verwijzer: nog geen directe FHIR-mapping vastgesteld.
// TODO: Terminologie voor Diagnose, SpecialismeDiagnose, ZorgType, ZorgProduct, UitvoerderSpecialisme en Verwijzer beoordelen (zie Terminologie).
// TODO: Beoordelen of Diagnose semantisch kan worden vergeleken met Nictiz GBB LogicalModelCondition (1.0.0-alpha.2).
