Logical: SIMVerrichting
Parent: Base
Id: SIMVerrichting
Title: "Verrichting (model)"
Description: "Generiek logisch model voor een verrichting binnen het Santeon Informatiemodel."
Characteristics: #can-be-target

// IBD-scope
* VerrichtingID 1..1 Identifier "Uniek ID (key) binnen patiënt per verrichting"
* Contact 0..1 Reference(SIMContact) "Contact waaraan de verrichting is gekoppeld"
* OperatieID 0..1 Identifier "Uniek ID (key) binnen patiënt per OK"
* Subtraject 0..1 Reference(SIMDBC) "DBC-subtraject waartoe de verrichting behoort"
* Patient 1..1 Reference(SIMPatient) "Patiënt op wie de verrichting betrekking heeft"
* VerrichtingType 1..1 CodeableConcept "Type verrichting"
* VerrichtingType ^definition = "Type verrichting, gecodeerd met NZa, SNOMED CT en/of DHD. Meerdere coderingen worden alleen gecombineerd wanneer zij hetzelfde verrichtingsconcept vertegenwoordigen."
// * VerrichtingAantal 0..1 integer "Aantal verrichtingen" // TODO: nog herzien
* VerrichtingStartDatum 0..1 dateTime "Datum en eventueel tijd waarop de verrichting is gestart"
* VerrichtingEindDatum 0..1 dateTime "Datum en eventueel tijd waarop de verrichting is beëindigd"
* AanvragerSpecialisme 0..1 CodeableConcept "Medisch specialisme dat de verrichting heeft aangevraagd"
* UitvoerderSpecialisme 0..1 CodeableConcept "Medisch specialisme dat de verrichting heeft uitgevoerd"
* VerrichtingCategorie 0..1 CodeableConcept "De categorie waarin de verrichting is ingedeeld."

// Buiten IBD-scope - nog niet meegenomen

// Terminologie
// Nog geen actieve bindingen. Te beoordelen:
// VerrichtingType: NZa, SNOMED CT, DHD.
// AanvragerSpecialisme: SpecialismeAGBCodelijst.
// UitvoerderSpecialisme: SpecialismeAGBCodelijst.
// VerrichtingCategorie: VerrichtingCategorieCodelijst.



// ============================================
// MAPPING 1: Herkomst - SIM CSV
// ============================================

Mapping: SIMVerrichtingFromSIMCSV
Id: SIMVerrichtingFromSIMCSV
Title: "SIM CSV"
Description: "Herleidbaarheid van SIMVerrichting-elementen naar de oorspronkelijke SIM CSV-attributen."
Source: SIMVerrichting
Target: "urn:santeon:sim:csv"

// IBD-scope
* VerrichtingID.value -> "Verrichting;VerrichtingID"
* Contact -> "Verrichting;ContactID" "ContactID is uniek binnen de patiënt; het SIMContact wordt gevonden met ContactID en Identificatienummer samen."
* OperatieID -> "Verrichting;OperatieID"
* Subtraject -> "Verrichting;SubtrajectNr" "SubtrajectNr wordt samen met Identificatienummer gekoppeld aan SIMDBC.SubtrajectNummer."
* Patient -> "Verrichting;Identificatienummer"
* VerrichtingType.coding.system -> "Verrichting;VerrichtingTypeCodeNZaSysteem, Verrichting;VerrichtingTypeCodeSnomedCTSyst, Verrichting;VerrichtingTypeCodeDHDSysteem"
* VerrichtingType.coding.code -> "Verrichting;VerrichtingTypeCodeNZa, Verrichting;VerrichtingTypeCodeSnomedCT, Verrichting;VerrichtingTypeCodeDHD"
* VerrichtingType.coding.display -> "Verrichting;VerrichtingTypeOmschrijvingNZa, Verrichting;VerrichtingTypeOmschrijvingSnomedCT, Verrichting;VerrichtingTypeOmschrijvingDHD"
// * VerrichtingAantal -> "Verrichting;VerrichtingAantal" // TODO: nog herzien
* VerrichtingStartDatum -> "Verrichting;VerrichtingStartDatum"
* VerrichtingEindDatum -> "Verrichting;VerrichtingEindDatum"
* AanvragerSpecialisme.coding.system -> "Verrichting;Aanvrager_SpecialismeSysteem"
* AanvragerSpecialisme.coding.code -> "Verrichting;Aanvrager_Specialisme"
* UitvoerderSpecialisme.coding.system -> "Verrichting;Uitvoerder_SpecialismeSysteem"
* UitvoerderSpecialisme.coding.code -> "Verrichting;Uitvoerder_Specialisme"
* VerrichtingCategorie.coding.system -> "Verrichting;VerrichtingCategorieSysteem"
* VerrichtingCategorie.coding.code -> "Verrichting;VerrichtingCategorieCode"
* VerrichtingCategorie.coding.display -> "Verrichting;VerrichtingCategorieOmschrijving"



// ============================================
// MAPPING 2: Semantische delta-analyse - SIMVerrichting naar Nictiz GBB-afsprakenmodel
// ============================================

Mapping: SIMVerrichtingToGBB
Id: SIMVerrichtingToGBB
Title: "Nictiz GBB-afsprakenmodel"
Description: "Semantische vergelijking tussen SIMVerrichting en Nictiz GBB Procedure (referentieversie 1.0.0-alpha.2). Legt per element binnen de IBD-scope de uitkomst van de vergelijking vast. Equivalent betekent dat het element is beoordeeld en er geen relevant semantisch verschil is vastgesteld. 🟡 Verschil vastgesteld of nader te beoordelen."
Source: SIMVerrichting
Target: "http://ig.nictiz.nl/gbb/StructureDefinition/LogicalModelProcedure"

// IBD-scope
* VerrichtingID -> "Procedure.feederAuditOriginatingSystemItemIds" "🟡 Verschil in cardinaliteit: SIMVerrichting 1..1, GBB 0..*."
* Patient -> "Procedure.subject.patient" "Equivalent"
* VerrichtingType -> "Procedure.procedureName" "🟡 Verschil in terminologiebinding: SIMVerrichting gebruikt NZa, SNOMED CT en/of DHD; GBB gebruikt een required SNOMED CT ValueSet."
* VerrichtingStartDatum -> "Procedure.startDateTime" "Equivalent"
* VerrichtingCategorie -> "Procedure.procedureType" "🟡 Verschil in terminologiebinding: SIM gebruikt lokale zorgprofielklassen (25 codes); GBB gebruikt een required SNOMED CT ValueSet (3 codes). Geen directe één-op-één-equivalentie."
* UitvoerderSpecialisme -> "Procedure.participations.performer[x]" "🟡 Verschil in structuur: SIMVerrichting legt het medisch specialisme rechtstreeks vast. Bij een uitvoerder van het type PractitionerRole beschrijft PractitionerRole.specialty het overeenkomstige gegeven."
* AanvragerSpecialisme -> "🟡 Geen GBB-element" "🟡 Verschil in reikwijdte: SIMVerrichting legt het medisch specialisme van de aanvrager vast. Het GBB-afsprakenmodel Procedure bevat hiervoor geen expliciet element."
// 🟡 Geen GBB: geen direct GBB-element vastgesteld; Contact, OperatieID, Subtraject, VerrichtingAantal.
// GBB-elementen zonder direct SIM-equivalent: currentActionState (1..1) en dateAndTimeActionstepPerformed (1..1).

// Buiten IBD-scope - nog niet meegenomen
// * VerrichtingEindDatum -> "Procedure.endDateTime"


// ============================================
// MAPPING 3: Technische vertaling, harmonisatie en conversie - SIMVerrichting naar ProcedureSan
// De omgekeerde mapping (ProcedureSan naar SIMVerrichting) wordt automatisch gegenereerd.
// ============================================

Mapping: SIMVerrichtingToFHIR
Id: SIMVerrichtingToFHIR
Title: "FHIR-mapping naar ProcedureSan"
Description: "Mapping van SIMVerrichting-elementen naar het Santeon FHIR-profiel ProcedureSan, inclusief harmonisatie met FHIR-standaarden en toelichting op benodigde conversies van gegevens uit SIM-CSV."
Source: SIMVerrichting
Target: "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/procedure-san"

// IBD-scope
* VerrichtingID -> "Procedure.identifier" "Afleiding: de waarde uit de SIM-CSV-kolom VerrichtingID wordt na hashing vastgelegd in Identifier.value."
* Patient -> "Procedure.subject" "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV wordt gebruikt voor de verwijzing naar de patiënt."
* Contact -> "Procedure.encounter" "Structuurconversie: ContactID en het patiëntidentificatienummer identificeren samen het contact waarnaar Procedure.encounter verwijst."
* VerrichtingType -> "Procedure.code" "Structuurconversie: per codesysteem worden systeem, code en omschrijving samengevoegd tot een Coding. Coderingen voor hetzelfde verrichtingsconcept worden opgenomen in één CodeableConcept. Voor NZa-zorgactiviteiten wordt de bronaanduiding NZa in Coding.system weergegeven als https://declaratie.nza.nl/zorgactiviteit."
* VerrichtingStartDatum -> "Procedure.performedPeriod.start" "Structuurconversie: bij een verrichting met tijdsduur wordt de werkelijke starttijd vastgelegd in performedPeriod.start. Dateshift volgens de afzonderlijke transformatiespecificatie. 🟠 In nl-core v1.0.0-alpha.2 noemt de omschrijving van performedPeriod.start zowel StartDateTime als ScheduledStartDateTime. De Nictiz-mappingtabel vermeldt bij dit pad alleen Procedure.ScheduledStartDateTime."
* VerrichtingEindDatum -> "Procedure.performedPeriod.end" "Structuurconversie: bij een verrichting met tijdsduur wordt de werkelijke eindtijd vastgelegd in performedPeriod.end. Dateshift volgens de afzonderlijke transformatiespecificatie."
* VerrichtingCategorie -> "Procedure.category" "Structuurconversie: codesysteem, code en omschrijving worden samengevoegd tot een Coding binnen Procedure.category. SIM-CSV gebruikt lokale zorgprofielklassen, nl-core-Procedure volgt de preferred binding van nl-core-Procedure aan de Nictiz VerrichtingCategorieCodelijst."
* UitvoerderSpecialisme -> "Procedure.performer.actor" "Structuurconversie: het SIM-CSV-veld bevat alleen het medisch specialisme van de uitvoerder. FHIR kan ook de individuele uitvoerder identificeren. In deze mapping verwijst Procedure.performer.actor naar een PractitionerRole met het specialisme in PractitionerRole.specialty."
* AanvragerSpecialisme -> "Procedure.basedOn" "Structuurconversie: het SIM-CSV-veld bevat alleen het medisch specialisme van de aanvrager. Als de bijbehorende aanvraag als ServiceRequest is vastgelegd, verwijst Procedure.basedOn naar die aanvraag. In deze mapping verwijst ServiceRequest.requester naar een PractitionerRole met het specialisme in PractitionerRole.specialty."
// ? * VerrichtingAantal -> 



// ============================================
// Status en openstaande controles
// ============================================

// Status: Ready for validation
// TODO: Procedure.status is verplicht in FHIR R4 en ontbreekt in de SIM-bron.
// TODO: verrichtingaantal -> wat houdt dat in in het SIM?
// TODO: FHIR-mapping uitwerken voor OperatieID en Subtraject.
// TODO: Terminologie voor VerrichtingType, AanvragerSpecialisme, UitvoerderSpecialisme en VerrichtingCategorie beoordelen (zie Terminologie).
