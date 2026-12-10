# Verrichting (model) - SIM on FHIR v0.1.0-snapshot-f2f42d0

## Logical Model: Verrichting (model) 

**Usages:**

* Refer to this Logical Model: [Contact (model)](StructureDefinition-SIMContact.md)

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-SIMVerrichting.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-SIMVerrichting.csv), [Excel](../StructureDefinition-SIMVerrichting.xlsx) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "SIMVerrichting",
  "extension" : [{
    "url" : "http://hl7.org/fhir/StructureDefinition/structuredefinition-type-characteristics",
    "valueCode" : "can-be-target"
  }],
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMVerrichting",
  "version" : "0.1.0-snapshot-f2f42d0",
  "name" : "SIMVerrichting",
  "title" : "Verrichting (model)",
  "status" : "draft",
  "date" : "2026-12-10T13:57:37+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "Generiek logisch model voor een verrichting binnen het Santeon Informatiemodel.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "fhirVersion" : "4.0.1",
  "mapping" : [{
    "identity" : "SIMVerrichtingFromSIMCSV",
    "uri" : "urn:santeon:sim:csv",
    "name" : "SIM CSV",
    "comment" : "Herleidbaarheid van SIMVerrichting-elementen naar de oorspronkelijke SIM CSV-attributen."
  },
  {
    "identity" : "SIMVerrichtingToGBB",
    "uri" : "http://ig.nictiz.nl/gbb/StructureDefinition/LogicalModelProcedure",
    "name" : "Nictiz GBB-afsprakenmodel",
    "comment" : "Semantische vergelijking tussen SIMVerrichting en Nictiz GBB Procedure (referentieversie 1.0.0-alpha.2). Legt per element binnen de IBD-scope de uitkomst van de vergelijking vast. Equivalent betekent dat het element is beoordeeld en er geen relevant semantisch verschil is vastgesteld. 🟡 Verschil vastgesteld of nader te beoordelen."
  },
  {
    "identity" : "SIMVerrichtingToFHIR",
    "uri" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/procedure-san",
    "name" : "FHIR-mapping naar ProcedureSan",
    "comment" : "Mapping van SIMVerrichting-elementen naar het Santeon FHIR-profiel ProcedureSan, inclusief harmonisatie met FHIR-standaarden en toelichting op benodigde conversies van gegevens uit SIM-CSV."
  }],
  "kind" : "logical",
  "abstract" : false,
  "type" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMVerrichting",
  "baseDefinition" : "http://hl7.org/fhir/StructureDefinition/Base",
  "derivation" : "specialization",
  "differential" : {
    "element" : [{
      "id" : "SIMVerrichting",
      "path" : "SIMVerrichting",
      "short" : "Verrichting (model)",
      "definition" : "Generiek logisch model voor een verrichting binnen het Santeon Informatiemodel."
    },
    {
      "id" : "SIMVerrichting.VerrichtingID",
      "path" : "SIMVerrichting.VerrichtingID",
      "short" : "Uniek ID (key) binnen patiënt per verrichting",
      "definition" : "Uniek ID (key) binnen patiënt per verrichting",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "Identifier"
      }],
      "mapping" : [{
        "identity" : "SIMVerrichtingToGBB",
        "map" : "Procedure.feederAuditOriginatingSystemItemIds",
        "comment" : "🟡 Verschil in cardinaliteit: SIMVerrichting 1..1, GBB 0..*."
      },
      {
        "identity" : "SIMVerrichtingToFHIR",
        "map" : "Procedure.identifier",
        "comment" : "Afleiding: de waarde uit de SIM-CSV-kolom VerrichtingID wordt na hashing vastgelegd in Identifier.value."
      }]
    },
    {
      "id" : "SIMVerrichting.VerrichtingID.value",
      "path" : "SIMVerrichting.VerrichtingID.value",
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;VerrichtingID"
      }]
    },
    {
      "id" : "SIMVerrichting.Contact",
      "path" : "SIMVerrichting.Contact",
      "short" : "Contact waaraan de verrichting is gekoppeld",
      "definition" : "Contact waaraan de verrichting is gekoppeld",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Reference",
        "targetProfile" : ["https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMContact"]
      }],
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;ContactID",
        "comment" : "ContactID is uniek binnen de patiënt; het SIMContact wordt gevonden met ContactID en Identificatienummer samen."
      },
      {
        "identity" : "SIMVerrichtingToFHIR",
        "map" : "Procedure.encounter",
        "comment" : "Structuurconversie: ContactID en het patiëntidentificatienummer identificeren samen het contact waarnaar Procedure.encounter verwijst."
      }]
    },
    {
      "id" : "SIMVerrichting.OperatieID",
      "path" : "SIMVerrichting.OperatieID",
      "short" : "Uniek ID (key) binnen patiënt per OK",
      "definition" : "Uniek ID (key) binnen patiënt per OK",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Identifier"
      }],
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;OperatieID"
      }]
    },
    {
      "id" : "SIMVerrichting.Subtraject",
      "path" : "SIMVerrichting.Subtraject",
      "short" : "DBC-subtraject waartoe de verrichting behoort",
      "definition" : "DBC-subtraject waartoe de verrichting behoort",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Reference",
        "targetProfile" : ["https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMDBC"]
      }],
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;SubtrajectNr",
        "comment" : "SubtrajectNr wordt samen met Identificatienummer gekoppeld aan SIMDBC.SubtrajectNummer."
      }]
    },
    {
      "id" : "SIMVerrichting.Patient",
      "path" : "SIMVerrichting.Patient",
      "short" : "Patiënt op wie de verrichting betrekking heeft",
      "definition" : "Patiënt op wie de verrichting betrekking heeft",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "Reference",
        "targetProfile" : ["https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMPatient"]
      }],
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;Identificatienummer"
      },
      {
        "identity" : "SIMVerrichtingToGBB",
        "map" : "Procedure.subject.patient",
        "comment" : "Equivalent"
      },
      {
        "identity" : "SIMVerrichtingToFHIR",
        "map" : "Procedure.subject",
        "comment" : "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV wordt gebruikt voor de verwijzing naar de patiënt."
      }]
    },
    {
      "id" : "SIMVerrichting.VerrichtingType",
      "path" : "SIMVerrichting.VerrichtingType",
      "short" : "Type verrichting",
      "definition" : "Type verrichting, gecodeerd met NZa, SNOMED CT en/of DHD. Meerdere coderingen worden alleen gecombineerd wanneer zij hetzelfde verrichtingsconcept vertegenwoordigen.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }],
      "mapping" : [{
        "identity" : "SIMVerrichtingToGBB",
        "map" : "Procedure.procedureName",
        "comment" : "🟡 Verschil in terminologiebinding: SIMVerrichting gebruikt NZa, SNOMED CT en/of DHD; GBB gebruikt een required SNOMED CT ValueSet."
      },
      {
        "identity" : "SIMVerrichtingToFHIR",
        "map" : "Procedure.code",
        "comment" : "Structuurconversie: per codesysteem worden systeem, code en omschrijving samengevoegd tot een Coding. Coderingen voor hetzelfde verrichtingsconcept worden opgenomen in één CodeableConcept. Voor NZa-zorgactiviteiten wordt de bronaanduiding NZa in Coding.system weergegeven als https://declaratie.nza.nl/zorgactiviteit."
      }]
    },
    {
      "id" : "SIMVerrichting.VerrichtingType.coding.system",
      "path" : "SIMVerrichting.VerrichtingType.coding.system",
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;VerrichtingTypeCodeNZaSysteem, Verrichting;VerrichtingTypeCodeSnomedCTSyst, Verrichting;VerrichtingTypeCodeDHDSysteem"
      }]
    },
    {
      "id" : "SIMVerrichting.VerrichtingType.coding.code",
      "path" : "SIMVerrichting.VerrichtingType.coding.code",
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;VerrichtingTypeCodeNZa, Verrichting;VerrichtingTypeCodeSnomedCT, Verrichting;VerrichtingTypeCodeDHD"
      }]
    },
    {
      "id" : "SIMVerrichting.VerrichtingType.coding.display",
      "path" : "SIMVerrichting.VerrichtingType.coding.display",
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;VerrichtingTypeOmschrijvingNZa, Verrichting;VerrichtingTypeOmschrijvingSnomedCT, Verrichting;VerrichtingTypeOmschrijvingDHD"
      }]
    },
    {
      "id" : "SIMVerrichting.VerrichtingStartDatum",
      "path" : "SIMVerrichting.VerrichtingStartDatum",
      "short" : "Datum en eventueel tijd waarop de verrichting is gestart",
      "definition" : "Datum en eventueel tijd waarop de verrichting is gestart",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "dateTime"
      }],
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;VerrichtingStartDatum"
      },
      {
        "identity" : "SIMVerrichtingToGBB",
        "map" : "Procedure.startDateTime",
        "comment" : "Equivalent"
      },
      {
        "identity" : "SIMVerrichtingToFHIR",
        "map" : "Procedure.performedPeriod.start",
        "comment" : "Structuurconversie: bij een verrichting met tijdsduur wordt de werkelijke starttijd vastgelegd in performedPeriod.start. Dateshift volgens de afzonderlijke transformatiespecificatie. 🟠 In nl-core v1.0.0-alpha.2 noemt de omschrijving van performedPeriod.start zowel StartDateTime als ScheduledStartDateTime. De Nictiz-mappingtabel vermeldt bij dit pad alleen Procedure.ScheduledStartDateTime."
      }]
    },
    {
      "id" : "SIMVerrichting.VerrichtingEindDatum",
      "path" : "SIMVerrichting.VerrichtingEindDatum",
      "short" : "Datum en eventueel tijd waarop de verrichting is beëindigd",
      "definition" : "Datum en eventueel tijd waarop de verrichting is beëindigd",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "dateTime"
      }],
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;VerrichtingEindDatum"
      },
      {
        "identity" : "SIMVerrichtingToFHIR",
        "map" : "Procedure.performedPeriod.end",
        "comment" : "Structuurconversie: bij een verrichting met tijdsduur wordt de werkelijke eindtijd vastgelegd in performedPeriod.end. Dateshift volgens de afzonderlijke transformatiespecificatie."
      }]
    },
    {
      "id" : "SIMVerrichting.AanvragerSpecialisme",
      "path" : "SIMVerrichting.AanvragerSpecialisme",
      "short" : "Medisch specialisme dat de verrichting heeft aangevraagd",
      "definition" : "Medisch specialisme dat de verrichting heeft aangevraagd",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }],
      "mapping" : [{
        "identity" : "SIMVerrichtingToGBB",
        "map" : "🟡 Geen GBB-element",
        "comment" : "🟡 Verschil in reikwijdte: SIMVerrichting legt het medisch specialisme van de aanvrager vast. Het GBB-afsprakenmodel Procedure bevat hiervoor geen expliciet element."
      },
      {
        "identity" : "SIMVerrichtingToFHIR",
        "map" : "Procedure.basedOn",
        "comment" : "Structuurconversie: het SIM-CSV-veld bevat alleen het medisch specialisme van de aanvrager. Als de bijbehorende aanvraag als ServiceRequest is vastgelegd, verwijst Procedure.basedOn naar die aanvraag. In deze mapping verwijst ServiceRequest.requester naar een PractitionerRole met het specialisme in PractitionerRole.specialty."
      }]
    },
    {
      "id" : "SIMVerrichting.AanvragerSpecialisme.coding.system",
      "path" : "SIMVerrichting.AanvragerSpecialisme.coding.system",
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;Aanvrager_SpecialismeSysteem"
      }]
    },
    {
      "id" : "SIMVerrichting.AanvragerSpecialisme.coding.code",
      "path" : "SIMVerrichting.AanvragerSpecialisme.coding.code",
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;Aanvrager_Specialisme"
      }]
    },
    {
      "id" : "SIMVerrichting.UitvoerderSpecialisme",
      "path" : "SIMVerrichting.UitvoerderSpecialisme",
      "short" : "Medisch specialisme dat de verrichting heeft uitgevoerd",
      "definition" : "Medisch specialisme dat de verrichting heeft uitgevoerd",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }],
      "mapping" : [{
        "identity" : "SIMVerrichtingToGBB",
        "map" : "Procedure.participations.performer[x]",
        "comment" : "🟡 Verschil in structuur: SIMVerrichting legt het medisch specialisme rechtstreeks vast. Bij een uitvoerder van het type PractitionerRole beschrijft PractitionerRole.specialty het overeenkomstige gegeven."
      },
      {
        "identity" : "SIMVerrichtingToFHIR",
        "map" : "Procedure.performer.actor",
        "comment" : "Structuurconversie: het SIM-CSV-veld bevat alleen het medisch specialisme van de uitvoerder. FHIR kan ook de individuele uitvoerder identificeren. In deze mapping verwijst Procedure.performer.actor naar een PractitionerRole met het specialisme in PractitionerRole.specialty."
      }]
    },
    {
      "id" : "SIMVerrichting.UitvoerderSpecialisme.coding.system",
      "path" : "SIMVerrichting.UitvoerderSpecialisme.coding.system",
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;Uitvoerder_SpecialismeSysteem"
      }]
    },
    {
      "id" : "SIMVerrichting.UitvoerderSpecialisme.coding.code",
      "path" : "SIMVerrichting.UitvoerderSpecialisme.coding.code",
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;Uitvoerder_Specialisme"
      }]
    },
    {
      "id" : "SIMVerrichting.VerrichtingCategorie",
      "path" : "SIMVerrichting.VerrichtingCategorie",
      "short" : "De categorie waarin de verrichting is ingedeeld.",
      "definition" : "De categorie waarin de verrichting is ingedeeld.",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }],
      "mapping" : [{
        "identity" : "SIMVerrichtingToGBB",
        "map" : "Procedure.procedureType",
        "comment" : "🟡 Verschil in terminologiebinding: SIM gebruikt lokale zorgprofielklassen (25 codes); GBB gebruikt een required SNOMED CT ValueSet (3 codes). Geen directe één-op-één-equivalentie."
      },
      {
        "identity" : "SIMVerrichtingToFHIR",
        "map" : "Procedure.category",
        "comment" : "Structuurconversie: codesysteem, code en omschrijving worden samengevoegd tot een Coding binnen Procedure.category. SIM-CSV gebruikt lokale zorgprofielklassen, nl-core-Procedure volgt de preferred binding van nl-core-Procedure aan de Nictiz VerrichtingCategorieCodelijst."
      }]
    },
    {
      "id" : "SIMVerrichting.VerrichtingCategorie.coding.system",
      "path" : "SIMVerrichting.VerrichtingCategorie.coding.system",
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;VerrichtingCategorieSysteem"
      }]
    },
    {
      "id" : "SIMVerrichting.VerrichtingCategorie.coding.code",
      "path" : "SIMVerrichting.VerrichtingCategorie.coding.code",
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;VerrichtingCategorieCode"
      }]
    },
    {
      "id" : "SIMVerrichting.VerrichtingCategorie.coding.display",
      "path" : "SIMVerrichting.VerrichtingCategorie.coding.display",
      "mapping" : [{
        "identity" : "SIMVerrichtingFromSIMCSV",
        "map" : "Verrichting;VerrichtingCategorieOmschrijving"
      }]
    }]
  }
}

```
