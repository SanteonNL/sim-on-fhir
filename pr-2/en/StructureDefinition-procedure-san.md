# Procedure (SAN) - SIM on FHIR v0.1.0-snapshot-f0eafeb

## Resource Profile: Procedure (SAN) 

**Usages:**

* Derived from this Profile: [Procedure (sb-cva)](StructureDefinition-sb-cva-procedure.md) and [Procedure (sb-ibd)](StructureDefinition-sb-ibd-procedure.md)

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-procedure-san.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-procedure-san.csv), [Excel](../StructureDefinition-procedure-san.xlsx), [Schematron](../StructureDefinition-procedure-san.sch) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "procedure-san",
  "extension" : [{
    "url" : "http://hl7.org/fhir/StructureDefinition/structuredefinition-imposeProfile",
    "valueCanonical" : "http://hl7.eu/fhir/base/StructureDefinition/procedure-eu-core"
  }],
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/procedure-san",
  "version" : "0.1.0-snapshot-f0eafeb",
  "name" : "ProcedureSan",
  "title" : "Procedure (SAN)",
  "status" : "draft",
  "date" : "2026-12-04T12:01:32+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "Santeon FHIR R4-profiel voor verrichtingen, gebaseerd op het Santeon Informatiemodel (SIMVerrichting) en afgeleid van Nictiz nl-core-Procedure.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "fhirVersion" : "4.0.1",
  "mapping" : [{
    "identity" : "ProcedureSanFromSIMVerrichting",
    "uri" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMVerrichting",
    "name" : "SIM Logical Model SIMVerrichting",
    "comment" : "Herkomst van de ProcedureSan-elementen in Verrichting (SIMVerrichting), met de conversietoelichting. Afgeleid van SIMVerrichtingToFHIR; wijzigingen alleen daar aanbrengen."
  },
  {
    "identity" : "ProcedureSanToNlCore",
    "uri" : "http://ig.nictiz.nl/gbb/StructureDefinition/nl-core-Procedure",
    "name" : "Nictiz nl-core-Procedure",
    "comment" : "Technische delta-analyse tussen ProcedureSan en Nictiz nl-core-Procedure (referentieversie 1.0.0-alpha.2). Legt per FHIR-element binnen de IBD-scope de uitkomst van de vergelijking vast. Equivalent betekent dat het element is beoordeeld en er geen relevant technisch verschil is vastgesteld. 🟡 Verschil vastgesteld of nader te beoordelen."
  },
  {
    "identity" : "requirements-Procedure",
    "uri" : "http://ig.nictiz.nl/gbb/Requirements/Procedure",
    "name" : "Information requirements for Procedure"
  },
  {
    "identity" : "lm-Procedure",
    "uri" : "http://ig.nictiz.nl/gbb/StructureDefinition/LogicalModelProcedure",
    "name" : "Logical model for Procedure"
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
  "type" : "Procedure",
  "baseDefinition" : "http://ig.nictiz.nl/gbb/StructureDefinition/nl-core-Procedure",
  "derivation" : "constraint",
  "differential" : {
    "element" : [{
      "id" : "Procedure",
      "path" : "Procedure"
    },
    {
      "id" : "Procedure.identifier",
      "path" : "Procedure.identifier",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.VerrichtingID",
        "comment" : "Direct: samengestelde identifier (system|value); het waardedeel wordt gehasht volgens de ETL-specificatie."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.identifier",
        "comment" : "🟡 nader te beoordelen"
      }]
    },
    {
      "id" : "Procedure.basedOn",
      "path" : "Procedure.basedOn",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.AanvragerSpecialisme",
        "comment" : "Structuurconversie: een contained ServiceRequest (status, intent = order, subject = dezelfde patiënt) met requester naar een contained PractitionerRole met specialty = AanvragerSpecialisme (AGB-specialismecode, systeem urn:oid:2.16.840.1.113883.2.4.6.7); basedOn verwijst naar die ServiceRequest; er wordt geen zorgverlener geïdentificeerd."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.basedOn",
        "comment" : "🟡 nader te beoordelen: SIM levert alleen het specialisme van de aanvrager."
      }]
    },
    {
      "id" : "Procedure.category",
      "path" : "Procedure.category",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.VerrichtingCategorie",
        "comment" : "Direct: SIM CodeableConcept wordt overgenomen als FHIR CodeableConcept."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.category",
        "comment" : "🟡 nader te beoordelen"
      }]
    },
    {
      "id" : "Procedure.code",
      "path" : "Procedure.code",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.VerrichtingType",
        "comment" : "Direct: NZa-, SNOMED CT- en DHD-coderingen worden alleen gecombineerd wanneer zij hetzelfde concept vertegenwoordigen. Het SIM-systeem NZa wordt in de NZa-coding https://declaratie.nza.nl/zorgactiviteit, het systeem van de lokale ValueSet local-verrichting-codes-nza."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.code",
        "comment" : "🟡 nader te beoordelen"
      }]
    },
    {
      "id" : "Procedure.subject",
      "path" : "Procedure.subject",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.PatientIdentificatienummer",
        "comment" : "Structuurconversie: Patient-reference op basis van identificatienummer."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.subject",
        "comment" : "🟡 nader te beoordelen"
      }]
    },
    {
      "id" : "Procedure.encounter",
      "path" : "Procedure.encounter",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.ContactID",
        "comment" : "Structuurconversie: Encounter-reference op basis van ContactID."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.encounter",
        "comment" : "🟡 nader te beoordelen"
      }]
    },
    {
      "id" : "Procedure.performed[x]:performedPeriod",
      "path" : "Procedure.performed[x]",
      "sliceName" : "performedPeriod",
      "type" : [{
        "code" : "Period"
      }]
    },
    {
      "id" : "Procedure.performed[x]:performedPeriod.start",
      "path" : "Procedure.performed[x].start",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.VerrichtingStartDatum",
        "comment" : "Structuurconversie: bij een verrichting met tijdsduur performedPeriod.start, anders performedDateTime; dateshift volgens afzonderlijke transformatiespecificatie."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.performed[x]:performedPeriod.start",
        "comment" : "🟡 nader te beoordelen"
      }]
    },
    {
      "id" : "Procedure.performed[x]:performedPeriod.end",
      "path" : "Procedure.performed[x].end",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.VerrichtingEindDatum",
        "comment" : "Structuurconversie: bij een verrichting met tijdsduur performedPeriod.end, anders performedDateTime; dateshift volgens afzonderlijke transformatiespecificatie."
      }]
    },
    {
      "id" : "Procedure.performer.actor",
      "path" : "Procedure.performer.actor",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.UitvoerderSpecialisme",
        "comment" : "Structuurconversie: een contained PractitionerRole met specialty = UitvoerderSpecialisme (AGB-specialismecode, systeem urn:oid:2.16.840.1.113883.2.4.6.7); performer.actor verwijst naar die PractitionerRole; er wordt geen zorgverlener geïdentificeerd."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.performer.actor",
        "comment" : "🟡 nader te beoordelen: SIM levert alleen het specialisme."
      }]
    }]
  }
}

```
