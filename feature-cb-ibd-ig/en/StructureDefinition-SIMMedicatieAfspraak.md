# Medicatieafspraak (model) - SIM on FHIR v0.1.0-snapshot-f2f42d0

## Logical Model: Medicatieafspraak (model) 

**Usages:**

* This Logical Model is not used by any profiles in this Specification

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-SIMMedicatieAfspraak.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-SIMMedicatieAfspraak.csv), [Excel](../StructureDefinition-SIMMedicatieAfspraak.xlsx) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "SIMMedicatieAfspraak",
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMMedicatieAfspraak",
  "version" : "0.1.0-snapshot-f2f42d0",
  "name" : "SIMMedicatieAfspraak",
  "title" : "Medicatieafspraak (model)",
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
  "description" : "Generiek logisch model voor een medicatieafspraak binnen het Santeon Informatiemodel.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "fhirVersion" : "4.0.1",
  "mapping" : [{
    "identity" : "SIMMedicatieAfspraakFromSIMCSV",
    "uri" : "urn:santeon:sim:csv",
    "name" : "SIM CSV",
    "comment" : "Herleidbaarheid van SIMMedicatieAfspraak-elementen naar de oorspronkelijke SIM CSV-attributen."
  },
  {
    "identity" : "SIMMedicatieAfspraakToFHIR",
    "uri" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/medicationRequest-san",
    "name" : "FHIR-mapping naar MedicationRequestSan",
    "comment" : "Mapping van SIMMedicatieAfspraak-elementen naar het Santeon FHIR-profiel MedicationRequestSan, inclusief harmonisatie met FHIR-standaarden en toelichting op benodigde conversies van gegevens uit SIM-CSV."
  }],
  "kind" : "logical",
  "abstract" : false,
  "type" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMMedicatieAfspraak",
  "baseDefinition" : "http://hl7.org/fhir/StructureDefinition/Base",
  "derivation" : "specialization",
  "differential" : {
    "element" : [{
      "id" : "SIMMedicatieAfspraak",
      "path" : "SIMMedicatieAfspraak",
      "short" : "Medicatieafspraak (model)",
      "definition" : "Generiek logisch model voor een medicatieafspraak binnen het Santeon Informatiemodel."
    },
    {
      "id" : "SIMMedicatieAfspraak.MedicatieAfspraakID",
      "path" : "SIMMedicatieAfspraak.MedicatieAfspraakID",
      "short" : "Uniek ID (key) binnen patiënt per medicatieafspraak",
      "definition" : "Uniek ID (key) binnen patiënt per medicatieafspraak",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "Identifier"
      }],
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakToFHIR",
        "map" : "MedicationRequest.identifier",
        "comment" : "MedicatieAfspraakID is de bron voor Identifier.value. Te bevestigen of de hash al in de SIM-CSV staat of tijdens de omzetting naar FHIR wordt berekend."
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.MedicatieAfspraakID.value",
      "path" : "SIMMedicatieAfspraak.MedicatieAfspraakID.value",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;MedicatieAfspraakID"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Patient",
      "path" : "SIMMedicatieAfspraak.Patient",
      "short" : "Patiënt op wie de medicatieafspraak betrekking heeft",
      "definition" : "Patiënt op wie de medicatieafspraak betrekking heeft",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "Reference",
        "targetProfile" : ["https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMPatient"]
      }],
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;Identificatienummer"
      },
      {
        "identity" : "SIMMedicatieAfspraakToFHIR",
        "map" : "MedicationRequest.subject",
        "comment" : "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV wordt gebruikt voor de verwijzing naar de patiënt op wie de medicatieafspraak betrekking heeft."
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Product",
      "path" : "SIMMedicatieAfspraak.Product",
      "short" : "Voorgeschreven geneesmiddel",
      "definition" : "Gecodeerde aanduiding van het voorgeschreven geneesmiddel. De IBD-indicatoren selecteren op de ATC-codering.",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Product.coding.system",
      "path" : "SIMMedicatieAfspraak.Product.coding.system",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;ProductCodeSysteem"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Product.coding.code",
      "path" : "SIMMedicatieAfspraak.Product.coding.code",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;ProductCode"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Product.coding.display",
      "path" : "SIMMedicatieAfspraak.Product.coding.display",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;ProductNaam"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Toedieningsweg",
      "path" : "SIMMedicatieAfspraak.Toedieningsweg",
      "short" : "Route waarlangs de medicatie wordt toegediend",
      "definition" : "Route waarlangs de medicatie wordt toegediend",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }],
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakToFHIR",
        "map" : "MedicationRequest.dosageInstruction.route",
        "comment" : "Structuurconversie: de codevelden voor de toedieningsweg uit de SIM-CSV vormen samen een Coding binnen MedicationRequest.dosageInstruction.route."
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Toedieningsweg.coding.system",
      "path" : "SIMMedicatieAfspraak.Toedieningsweg.coding.system",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;ToedieningswegSystem"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Toedieningsweg.coding.code",
      "path" : "SIMMedicatieAfspraak.Toedieningsweg.coding.code",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;ToedieningswegCode"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Toedieningsweg.coding.display",
      "path" : "SIMMedicatieAfspraak.Toedieningsweg.coding.display",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;Toedieningsweg"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Doseerduur",
      "path" : "SIMMedicatieAfspraak.Doseerduur",
      "short" : "Duur waarvoor de medicatie is voorgeschreven",
      "definition" : "Duur waarvoor de medicatie is voorgeschreven",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Duration"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Doseerduur.value",
      "path" : "SIMMedicatieAfspraak.Doseerduur.value",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;Doseerduur"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.Doseerduur.code",
      "path" : "SIMMedicatieAfspraak.Doseerduur.code",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;DoseerDuurEenheid"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.GebruiksperiodeStart",
      "path" : "SIMMedicatieAfspraak.GebruiksperiodeStart",
      "short" : "Datum en eventueel tijd waarop de gebruiksinstructie van deze medicatieafspraak ingaat",
      "definition" : "Datum en eventueel tijd waarop de gebruiksinstructie van deze medicatieafspraak ingaat",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "dateTime"
      }],
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;MedicationRequestDosageInstructionTimingRepeatBoundsPeriodStart"
      },
      {
        "identity" : "SIMMedicatieAfspraakToFHIR",
        "map" : "MedicationRequest.dosageInstruction.timing.repeat.boundsPeriod.start",
        "comment" : "Structuurconversie: SIMMedicatieAfspraak.GebruiksperiodeStart wordt met behoud van datumprecisie vastgelegd als het begin van de gebruiksperiode waarop de doseerinstructie van toepassing is."
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.MedicatieAfspraakStatus",
      "path" : "SIMMedicatieAfspraak.MedicatieAfspraakStatus",
      "short" : "Status van de medicatieafspraak",
      "definition" : "Status van de medicatieafspraak",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Coding"
      }],
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakToFHIR",
        "map" : "MedicationRequest.status",
        "comment" : "Datatypeconversie: de code uit SIMMedicatieAfspraak.MedicatieAfspraakStatus (Coding) wordt vastgelegd als FHIR code. Voor active, completed, stopped en cancelled is rechtstreekse overname mogelijk als de betekenis in het broncodestelsel overeenkomt. De overige broncodes moeten nog worden beoordeeld."
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.MedicatieAfspraakStatus.system",
      "path" : "SIMMedicatieAfspraak.MedicatieAfspraakStatus.system",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;MedicatieAfspraakStatusSysteem"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.MedicatieAfspraakStatus.code",
      "path" : "SIMMedicatieAfspraak.MedicatieAfspraakStatus.code",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;MedicatieAfspraakStatus"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.VoorschrijverSpecialisme",
      "path" : "SIMMedicatieAfspraak.VoorschrijverSpecialisme",
      "short" : "Medisch specialisme van de voorschrijver",
      "definition" : "Medisch specialisme van de voorschrijver",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.VoorschrijverSpecialisme.coding.system",
      "path" : "SIMMedicatieAfspraak.VoorschrijverSpecialisme.coding.system",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;Voorschrijver_SpecialismeSysteem"
      }]
    },
    {
      "id" : "SIMMedicatieAfspraak.VoorschrijverSpecialisme.coding.code",
      "path" : "SIMMedicatieAfspraak.VoorschrijverSpecialisme.coding.code",
      "mapping" : [{
        "identity" : "SIMMedicatieAfspraakFromSIMCSV",
        "map" : "MedicatieAfspraak;Voorschrijver_Specialisme"
      }]
    }]
  }
}

```
