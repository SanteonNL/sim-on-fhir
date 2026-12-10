Logical: SIMContact
Parent: Base
Id: SIMContact
Title: "Contact (model)"
Description: "Generiek logisch model voor een zorgcontact binnen het Santeon Informatiemodel."
Characteristics: #can-be-target

// IBD-scope
* ContactID 1..1 Identifier "Uniek ID (key) binnen patiënt per contact"
* Verrichting 0..* Reference(SIMVerrichting) "Verrichtingen die aan het contact zijn gekoppeld"
* Subtraject 0..1 Reference(SIMDBC) "DBC-subtraject waartoe het contact behoort"
* Patient 1..1 Reference(SIMPatient) "Patiënt op wie het contact betrekking heeft"
* ContactType 0..1 Coding "Type zorgcontact, bijvoorbeeld poliklinisch, klinisch of spoedeisend"
* ContactPrioriteit 0..1 CodeableConcept "Urgentie van het zorgcontact"
* Bestemming 0..1 CodeableConcept "Bestemming van de patiënt na het zorgcontact"
* BeginDatumTijd 0..1 dateTime "Datum en eventueel tijd waarop het contact is begonnen"
* EindDatumTijd 0..1 dateTime "Datum en eventueel tijd waarop het contact is beëindigd"
* ContactMet 0..1 Coding "Specialisme dat verantwoordelijk is voor het contact"

// Buiten IBD-scope - nog niet meegenomen
// * AfspraakID 0..1 Identifier "Identificatienummer van de afspraak"
// * ProbleemID 0..1 Identifier "Identificatienummer van het gerelateerde probleem"
// * Herkomst 0..1 CodeableConcept "Herkomst van de patiënt voorafgaand aan het zorgcontact"
// * ZorgaanbiederIdentificatienummer 0..1 Identifier "Identificatienummer van de verantwoordelijke zorgaanbieder"
// * OrganisatieNaam 0..1 string "Naam van de zorgaanbieder"
// * OrganisatieLocatie 0..1 string "Naam van de locatie waar het zorgcontact plaatsvindt"

// Terminologie
* ContactPrioriteit from http://terminology.hl7.org/ValueSet/v3-ActPriority (example)
// Nog te beoordelen:
// ContactType: Santeon_ContactTypeCodelijst.
// ContactMet: SpecialismeAGBCodelijst.
// Bestemming: BestemmingCodelijst controleren.
// Herkomst: HerkomstCodelijst controleren.



// ============================================
// MAPPING 1: Herkomst - SIM CSV
// ============================================

Mapping: SIMContactFromSIMCSV
Id: SIMContactFromSIMCSV
Title: "SIM CSV"
Description: "Herleidbaarheid van SIMContact-elementen naar de oorspronkelijke SIM CSV-attributen."
Source: SIMContact
Target: "urn:santeon:sim:csv"

// IBD-scope
* ContactID.value -> "Contact;ContactID"
* Verrichting -> "Contact;VerrichtingID" "VerrichtingID is uniek binnen de patiënt; de SIMVerrichting wordt gevonden met VerrichtingID en Identificatienummer samen."
* Subtraject -> "Contact;SubtrajectNr" "SubtrajectNr wordt samen met Identificatienummer gekoppeld aan SIMDBC.SubtrajectNummer."
* Patient -> "Contact;Identificatienummer"
* ContactType.system -> "Contact;ContactTypeCodeSysteem"
* ContactType.code -> "Contact;ContactTypeCode"
* ContactType.display -> "Contact;ContactTypeOmschrijving"
* ContactPrioriteit.coding.system -> "Contact;EncounterPriorityCodingSystem"
* ContactPrioriteit.coding.code -> "Contact;EncounterPriorityCodingCode"
* ContactPrioriteit.coding.display -> "Contact;EncounterPriorityCodingDisplay"
* Bestemming.coding.system -> "Contact;BestemmingCodeSysteem"
* Bestemming.coding.code -> "Contact;BestemmingCode"
* Bestemming.coding.display -> "Contact;BestemmingOmschrijving"
* BeginDatumTijd -> "Contact;BeginDatumTijd"
* EindDatumTijd -> "Contact;EindDatumTijd"
* ContactMet.system -> "Contact;ContactMetSysteem"
* ContactMet.code -> "Contact;ContactMet"

// Buiten IBD-scope - nog niet meegenomen
// * AfspraakID.value -> "Contact;AfspraakID"
// * ProbleemID.value -> "Contact;ProbleemID"
// * Herkomst.coding.system -> "Contact;HerkomstCodeSysteem"
// * Herkomst.coding.code -> "Contact;HerkomstCode"
// * Herkomst.coding.display -> "Contact;HerkomstOmschrijving"
// * ZorgaanbiederIdentificatienummer.value -> "Contact;ZorgaanbiederIdentificatienummer"
// * OrganisatieNaam -> "Contact;OrganisatieNaam"
// * OrganisatieLocatie -> "Contact;OrganisatieLocatie"


// ============================================
// MAPPING 2: Semantische delta-analyse - SIMContact naar Nictiz GBB-afsprakenmodel
// ============================================

// Geen mapping: Nictiz GBB (referentieversie 1.0.0-alpha.2) bevat geen
// overeenkomstig afsprakenmodel voor een zorgcontact (Encounter).
// Ook in 1.0.0-alpha.1 was dit niet beschikbaar.


// ============================================
// MAPPING 3: Technische vertaling, harmonisatie en conversie - SIMContact naar EncounterSan
// De omgekeerde mapping (EncounterSan naar SIMContact) wordt automatisch gegenereerd.
// ============================================

Mapping: SIMContactToFHIR
Id: SIMContactToFHIR
Title: "FHIR-mapping naar EncounterSan"
Description: "Mapping van SIMContact-elementen naar het Santeon FHIR-profiel EncounterSan, inclusief harmonisatie met FHIR-standaarden en toelichting op benodigde conversies van gegevens uit SIM-CSV."
Source: SIMContact
Target: "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/encounter-san"

// IBD-scope
* ContactID -> "Encounter.identifier" "Afleiding: de waarde uit de SIM-CSV-kolom ContactID wordt na hashing vastgelegd in Identifier.value."
* Patient -> "Encounter.subject" "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV wordt gebruikt voor de verwijzing naar de patiënt op wie het contact betrekking heeft."
* Subtraject -> "Encounter.episodeOfCare" "Structuurconversie: het subtrajectnummer en het patiëntidentificatienummer uit de SIM-CSV worden gebruikt voor de verwijzing naar het bijbehorende DBC-subtraject, als dit als EpisodeOfCare is vastgelegd."
* ContactType -> "Encounter.class" "Structuurconversie: de SIM-CSV-velden voor het contacttype vormen samen de Coding in Encounter.class. De aansluiting van Santeon_ContactTypeCodelijst op de extensible FHIR R4-binding aan v3.ActEncounterCode moet nog worden beoordeeld."
* ContactPrioriteit -> "Encounter.priority" "Structuurconversie: de SIM-CSV-velden voor de contactprioriteit vormen samen een Coding binnen Encounter.priority. FHIR R4 heeft hiervoor een example-binding aan v3.ActPriority."
* Bestemming -> "Encounter.hospitalization.dischargeDisposition" "Structuurconversie: als de bestemming in de SIM-CSV beschrijft waar de patiënt na ontslag naartoe gaat, worden de bijbehorende codevelden opgenomen als Coding binnen Encounter.hospitalization.dischargeDisposition."
* BeginDatumTijd -> "Encounter.period.start" "Structuurconversie: BeginDatumTijd wordt vastgelegd als het begin van de contactperiode. Dateshift volgens de afzonderlijke transformatiespecificatie."
* EindDatumTijd -> "Encounter.period.end" "Structuurconversie: EindDatumTijd wordt vastgelegd als het einde van de contactperiode. Dateshift volgens de afzonderlijke transformatiespecificatie."

// ContactMet: FHIR-doelpad nog te bepalen. Bevestigen of de bron het verantwoordelijke specialisme van het contact beschrijft of het specialisme van een deelnemende zorgverlener.
// * ContactMet -> "Encounter.serviceType" "Structuurconversie: als ContactMet is gevuld, vormen de SIM-CSV-kolommen ContactMetSysteem en ContactMet samen een Coding binnen Encounter.serviceType."
// Verrichting: de koppeling met het contact wordt vanuit SIMVerrichting vastgelegd via Procedure.encounter.

// Buiten IBD-scope - nog niet meegenomen
// * AfspraakID -> "Encounter.appointment" "Verwijzing naar de afspraak op basis van AfspraakID."
// * Herkomst -> "Encounter.hospitalization.admitSource" "Van toepassing als Herkomst de opnameherkomst beschrijft."
// * ZorgaanbiederIdentificatienummer -> "Encounter.serviceProvider" "Verwijzing naar de zorgaanbieder op basis van het identificatienummer."



// ============================================
// Status en openstaande controles
// ============================================

// Status: In progress
// TODO: Encounter.status is verplicht in FHIR R4; herkomst of gevalideerde afleidingsregel vaststellen.
// TODO: Encounter.class is verplicht in FHIR R4, maar ContactType is nullable in de bron.
// TODO: Verrichting: geen directe mapping tenzij de verrichting daadwerkelijk de reden voor het contact is; de relatie loopt primair via Procedure.encounter.
// TODO: ContactMet: via PractitionerRole.specialty indien een passende PractitionerRole kan worden geïdentificeerd.
// TODO: ProbleemID (buiten IBD-scope): eventueel Encounter.reasonReference naar Condition, alleen indien het probleem de reden voor het contact is.
// TODO: OrganisatieNaam en OrganisatieLocatie (buiten IBD-scope): via Organization.name en Location.name, met een passende Location-reference in Encounter.location.location.
// TODO: Terminologie voor ContactType, ContactMet, Bestemming en Herkomst beoordelen (zie Terminologie).
// TODO: GBB-delta-analyse uitvoeren zodra Nictiz een passend generiek Encounter-afsprakenmodel publiceert.
