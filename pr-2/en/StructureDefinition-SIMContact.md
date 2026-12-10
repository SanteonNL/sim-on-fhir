# Contact (model) - SIM on FHIR v0.1.0-snapshot-ebc5df9

## Logical Model: Contact (model) 

**Usages:**

* Refer to this Logical Model: [Fasering (model)](StructureDefinition-SIMFasering.md) and [Verrichting (model)](StructureDefinition-SIMVerrichting.md)

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-SIMContact.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-SIMContact.csv), [Excel](../StructureDefinition-SIMContact.xlsx) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "SIMContact",
  "extension" : [{
    "url" : "http://hl7.org/fhir/StructureDefinition/structuredefinition-type-characteristics",
    "valueCode" : "can-be-target"
  }],
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMContact",
  "version" : "0.1.0-snapshot-ebc5df9",
  "name" : "SIMContact",
  "title" : "Contact (model)",
  "status" : "draft",
  "date" : "2026-12-10T13:57:33+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "Generiek logisch model voor een zorgcontact binnen het Santeon Informatiemodel.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "fhirVersion" : "4.0.1",
  "mapping" : [{
    "identity" : "SIMContactFromSIMCSV",
    "uri" : "urn:santeon:sim:csv",
    "name" : "SIM CSV",
    "comment" : "Herleidbaarheid van SIMContact-elementen naar de oorspronkelijke SIM CSV-attributen."
  },
  {
    "identity" : "SIMContactToFHIR",
    "uri" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/encounter-san",
    "name" : "FHIR-mapping naar EncounterSan",
    "comment" : "Mapping van SIMContact-elementen naar het Santeon FHIR-profiel EncounterSan, inclusief harmonisatie met FHIR-standaarden en toelichting op benodigde conversies van gegevens uit SIM-CSV."
  }],
  "kind" : "logical",
  "abstract" : false,
  "type" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMContact",
  "baseDefinition" : "http://hl7.org/fhir/StructureDefinition/Base",
  "derivation" : "specialization",
  "differential" : {
    "element" : [{
      "id" : "SIMContact",
      "path" : "SIMContact",
      "short" : "Contact (model)",
      "definition" : "Generiek logisch model voor een zorgcontact binnen het Santeon Informatiemodel."
    },
    {
      "id" : "SIMContact.ContactID",
      "path" : "SIMContact.ContactID",
      "short" : "Uniek ID (key) binnen patiënt per contact",
      "definition" : "Uniek ID (key) binnen patiënt per contact",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "Identifier"
      }],
      "mapping" : [{
        "identity" : "SIMContactToFHIR",
        "map" : "Encounter.identifier",
        "comment" : "Afleiding: de waarde uit de SIM-CSV-kolom ContactID wordt na hashing vastgelegd in Identifier.value."
      }]
    },
    {
      "id" : "SIMContact.ContactID.value",
      "path" : "SIMContact.ContactID.value",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;ContactID"
      }]
    },
    {
      "id" : "SIMContact.Verrichting",
      "path" : "SIMContact.Verrichting",
      "short" : "Verrichtingen die aan het contact zijn gekoppeld",
      "definition" : "Verrichtingen die aan het contact zijn gekoppeld",
      "min" : 0,
      "max" : "*",
      "type" : [{
        "code" : "Reference",
        "targetProfile" : ["https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMVerrichting"]
      }],
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;VerrichtingID",
        "comment" : "VerrichtingID is uniek binnen de patiënt; de SIMVerrichting wordt gevonden met VerrichtingID en Identificatienummer samen."
      }]
    },
    {
      "id" : "SIMContact.Subtraject",
      "path" : "SIMContact.Subtraject",
      "short" : "DBC-subtraject waartoe het contact behoort",
      "definition" : "DBC-subtraject waartoe het contact behoort",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Reference",
        "targetProfile" : ["https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMDBC"]
      }],
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;SubtrajectNr",
        "comment" : "SubtrajectNr wordt samen met Identificatienummer gekoppeld aan SIMDBC.SubtrajectNummer."
      },
      {
        "identity" : "SIMContactToFHIR",
        "map" : "Encounter.episodeOfCare",
        "comment" : "Structuurconversie: het subtrajectnummer en het patiëntidentificatienummer uit de SIM-CSV worden gebruikt voor de verwijzing naar het bijbehorende DBC-subtraject, als dit als EpisodeOfCare is vastgelegd."
      }]
    },
    {
      "id" : "SIMContact.Patient",
      "path" : "SIMContact.Patient",
      "short" : "Patiënt op wie het contact betrekking heeft",
      "definition" : "Patiënt op wie het contact betrekking heeft",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "Reference",
        "targetProfile" : ["https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMPatient"]
      }],
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;Identificatienummer"
      },
      {
        "identity" : "SIMContactToFHIR",
        "map" : "Encounter.subject",
        "comment" : "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV wordt gebruikt voor de verwijzing naar de patiënt op wie het contact betrekking heeft."
      }]
    },
    {
      "id" : "SIMContact.ContactType",
      "path" : "SIMContact.ContactType",
      "short" : "Type zorgcontact, bijvoorbeeld poliklinisch, klinisch of spoedeisend",
      "definition" : "Type zorgcontact, bijvoorbeeld poliklinisch, klinisch of spoedeisend",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Coding"
      }],
      "mapping" : [{
        "identity" : "SIMContactToFHIR",
        "map" : "Encounter.class",
        "comment" : "Structuurconversie: de SIM-CSV-velden voor het contacttype vormen samen de Coding in Encounter.class. De aansluiting van Santeon_ContactTypeCodelijst op de extensible FHIR R4-binding aan v3.ActEncounterCode moet nog worden beoordeeld."
      }]
    },
    {
      "id" : "SIMContact.ContactType.system",
      "path" : "SIMContact.ContactType.system",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;ContactTypeCodeSysteem"
      }]
    },
    {
      "id" : "SIMContact.ContactType.code",
      "path" : "SIMContact.ContactType.code",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;ContactTypeCode"
      }]
    },
    {
      "id" : "SIMContact.ContactType.display",
      "path" : "SIMContact.ContactType.display",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;ContactTypeOmschrijving"
      }]
    },
    {
      "id" : "SIMContact.ContactPrioriteit",
      "path" : "SIMContact.ContactPrioriteit",
      "short" : "Urgentie van het zorgcontact",
      "definition" : "Urgentie van het zorgcontact",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }],
      "binding" : {
        "strength" : "example",
        "valueSet" : "http://terminology.hl7.org/ValueSet/v3-ActPriority"
      },
      "mapping" : [{
        "identity" : "SIMContactToFHIR",
        "map" : "Encounter.priority",
        "comment" : "Structuurconversie: de SIM-CSV-velden voor de contactprioriteit vormen samen een Coding binnen Encounter.priority. FHIR R4 heeft hiervoor een example-binding aan v3.ActPriority."
      }]
    },
    {
      "id" : "SIMContact.ContactPrioriteit.coding.system",
      "path" : "SIMContact.ContactPrioriteit.coding.system",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;EncounterPriorityCodingSystem"
      }]
    },
    {
      "id" : "SIMContact.ContactPrioriteit.coding.code",
      "path" : "SIMContact.ContactPrioriteit.coding.code",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;EncounterPriorityCodingCode"
      }]
    },
    {
      "id" : "SIMContact.ContactPrioriteit.coding.display",
      "path" : "SIMContact.ContactPrioriteit.coding.display",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;EncounterPriorityCodingDisplay"
      }]
    },
    {
      "id" : "SIMContact.Bestemming",
      "path" : "SIMContact.Bestemming",
      "short" : "Bestemming van de patiënt na het zorgcontact",
      "definition" : "Bestemming van de patiënt na het zorgcontact",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }],
      "mapping" : [{
        "identity" : "SIMContactToFHIR",
        "map" : "Encounter.hospitalization.dischargeDisposition",
        "comment" : "Structuurconversie: als de bestemming in de SIM-CSV beschrijft waar de patiënt na ontslag naartoe gaat, worden de bijbehorende codevelden opgenomen als Coding binnen Encounter.hospitalization.dischargeDisposition."
      }]
    },
    {
      "id" : "SIMContact.Bestemming.coding.system",
      "path" : "SIMContact.Bestemming.coding.system",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;BestemmingCodeSysteem"
      }]
    },
    {
      "id" : "SIMContact.Bestemming.coding.code",
      "path" : "SIMContact.Bestemming.coding.code",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;BestemmingCode"
      }]
    },
    {
      "id" : "SIMContact.Bestemming.coding.display",
      "path" : "SIMContact.Bestemming.coding.display",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;BestemmingOmschrijving"
      }]
    },
    {
      "id" : "SIMContact.BeginDatumTijd",
      "path" : "SIMContact.BeginDatumTijd",
      "short" : "Datum en eventueel tijd waarop het contact is begonnen",
      "definition" : "Datum en eventueel tijd waarop het contact is begonnen",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "dateTime"
      }],
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;BeginDatumTijd"
      },
      {
        "identity" : "SIMContactToFHIR",
        "map" : "Encounter.period.start",
        "comment" : "Structuurconversie: BeginDatumTijd wordt vastgelegd als het begin van de contactperiode. Dateshift volgens de afzonderlijke transformatiespecificatie."
      }]
    },
    {
      "id" : "SIMContact.EindDatumTijd",
      "path" : "SIMContact.EindDatumTijd",
      "short" : "Datum en eventueel tijd waarop het contact is beëindigd",
      "definition" : "Datum en eventueel tijd waarop het contact is beëindigd",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "dateTime"
      }],
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;EindDatumTijd"
      },
      {
        "identity" : "SIMContactToFHIR",
        "map" : "Encounter.period.end",
        "comment" : "Structuurconversie: EindDatumTijd wordt vastgelegd als het einde van de contactperiode. Dateshift volgens de afzonderlijke transformatiespecificatie."
      }]
    },
    {
      "id" : "SIMContact.ContactMet",
      "path" : "SIMContact.ContactMet",
      "short" : "Specialisme dat verantwoordelijk is voor het contact",
      "definition" : "Specialisme dat verantwoordelijk is voor het contact",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Coding"
      }]
    },
    {
      "id" : "SIMContact.ContactMet.system",
      "path" : "SIMContact.ContactMet.system",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;ContactMetSysteem"
      }]
    },
    {
      "id" : "SIMContact.ContactMet.code",
      "path" : "SIMContact.ContactMet.code",
      "mapping" : [{
        "identity" : "SIMContactFromSIMCSV",
        "map" : "Contact;ContactMet"
      }]
    }]
  }
}

```
