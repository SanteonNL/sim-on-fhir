# Encounter (SAN) - SIM on FHIR v0.1.0-snapshot-ebc5df9

## Resource Profile: Encounter (SAN) 

**Usages:**

* This Profile is not used by any profiles in this Specification

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-encounter-san.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-encounter-san.csv), [Excel](../StructureDefinition-encounter-san.xlsx), [Schematron](../StructureDefinition-encounter-san.sch) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "encounter-san",
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/encounter-san",
  "version" : "0.1.0-snapshot-ebc5df9",
  "name" : "EncounterSan",
  "title" : "Encounter (SAN)",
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
  "description" : "Santeon FHIR R4-profiel voor zorgcontacten, gebaseerd op het Santeon Informatiemodel (SIMContact) en afgeleid van FHIR R4 Encounter.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "fhirVersion" : "4.0.1",
  "mapping" : [{
    "identity" : "EncounterSanFromSIMContact",
    "uri" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMContact",
    "name" : "SIM Logical Model SIMContact",
    "comment" : "Herkomst van de EncounterSan-elementen in Contact (SIMContact), met de conversietoelichting. Afgeleid van SIMContactToFHIR; wijzigingen alleen daar aanbrengen."
  },
  {
    "identity" : "workflow",
    "uri" : "http://hl7.org/fhir/workflow",
    "name" : "Workflow Pattern"
  },
  {
    "identity" : "rim",
    "uri" : "http://hl7.org/v3",
    "name" : "RIM Mapping"
  },
  {
    "identity" : "w5",
    "uri" : "http://hl7.org/fhir/fivews",
    "name" : "FiveWs Pattern Mapping"
  },
  {
    "identity" : "v2",
    "uri" : "http://hl7.org/v2",
    "name" : "HL7 v2 Mapping"
  }],
  "kind" : "resource",
  "abstract" : false,
  "type" : "Encounter",
  "baseDefinition" : "http://hl7.org/fhir/StructureDefinition/Encounter",
  "derivation" : "constraint",
  "differential" : {
    "element" : [{
      "id" : "Encounter",
      "path" : "Encounter"
    },
    {
      "id" : "Encounter.identifier",
      "path" : "Encounter.identifier",
      "mapping" : [{
        "identity" : "EncounterSanFromSIMContact",
        "map" : "SIMContact.ContactID",
        "comment" : "Afleiding: de waarde uit de SIM-CSV-kolom ContactID wordt na hashing vastgelegd in Identifier.value."
      }]
    },
    {
      "id" : "Encounter.class",
      "path" : "Encounter.class",
      "mapping" : [{
        "identity" : "EncounterSanFromSIMContact",
        "map" : "SIMContact.ContactType",
        "comment" : "Structuurconversie: de SIM-CSV-velden voor het contacttype vormen samen de Coding in Encounter.class. De aansluiting van Santeon_ContactTypeCodelijst op de extensible FHIR R4-binding aan v3.ActEncounterCode moet nog worden beoordeeld."
      }]
    },
    {
      "id" : "Encounter.priority",
      "path" : "Encounter.priority",
      "mapping" : [{
        "identity" : "EncounterSanFromSIMContact",
        "map" : "SIMContact.ContactPrioriteit",
        "comment" : "Structuurconversie: de SIM-CSV-velden voor de contactprioriteit vormen samen een Coding binnen Encounter.priority. FHIR R4 heeft hiervoor een example-binding aan v3.ActPriority."
      }]
    },
    {
      "id" : "Encounter.subject",
      "path" : "Encounter.subject",
      "mapping" : [{
        "identity" : "EncounterSanFromSIMContact",
        "map" : "SIMContact.Patient",
        "comment" : "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV wordt gebruikt voor de verwijzing naar de patiënt op wie het contact betrekking heeft."
      }]
    },
    {
      "id" : "Encounter.episodeOfCare",
      "path" : "Encounter.episodeOfCare",
      "mapping" : [{
        "identity" : "EncounterSanFromSIMContact",
        "map" : "SIMContact.Subtraject",
        "comment" : "Structuurconversie: het subtrajectnummer en het patiëntidentificatienummer uit de SIM-CSV worden gebruikt voor de verwijzing naar het bijbehorende DBC-subtraject, als dit als EpisodeOfCare is vastgelegd."
      }]
    },
    {
      "id" : "Encounter.period.start",
      "path" : "Encounter.period.start",
      "mapping" : [{
        "identity" : "EncounterSanFromSIMContact",
        "map" : "SIMContact.BeginDatumTijd",
        "comment" : "Structuurconversie: BeginDatumTijd wordt vastgelegd als het begin van de contactperiode. Dateshift volgens de afzonderlijke transformatiespecificatie."
      }]
    },
    {
      "id" : "Encounter.period.end",
      "path" : "Encounter.period.end",
      "mapping" : [{
        "identity" : "EncounterSanFromSIMContact",
        "map" : "SIMContact.EindDatumTijd",
        "comment" : "Structuurconversie: EindDatumTijd wordt vastgelegd als het einde van de contactperiode. Dateshift volgens de afzonderlijke transformatiespecificatie."
      }]
    },
    {
      "id" : "Encounter.hospitalization.dischargeDisposition",
      "path" : "Encounter.hospitalization.dischargeDisposition",
      "mapping" : [{
        "identity" : "EncounterSanFromSIMContact",
        "map" : "SIMContact.Bestemming",
        "comment" : "Structuurconversie: als de bestemming in de SIM-CSV beschrijft waar de patiënt na ontslag naartoe gaat, worden de bijbehorende codevelden opgenomen als Coding binnen Encounter.hospitalization.dischargeDisposition."
      }]
    }]
  }
}

```
