# Procedure (SAN) - SIM on FHIR v0.1.0-snapshot-ebc5df9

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
  "version" : "0.1.0-snapshot-ebc5df9",
  "name" : "ProcedureSan",
  "title" : "Procedure (SAN)",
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
        "comment" : "Afleiding: de waarde uit de SIM-CSV-kolom VerrichtingID wordt na hashing vastgelegd in Identifier.value."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.identifier",
        "comment" : "Equivalent"
      }]
    },
    {
      "id" : "Procedure.basedOn",
      "path" : "Procedure.basedOn",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.AanvragerSpecialisme",
        "comment" : "Structuurconversie: het SIM-CSV-veld bevat alleen het medisch specialisme van de aanvrager. Als de bijbehorende aanvraag als ServiceRequest is vastgelegd, verwijst Procedure.basedOn naar die aanvraag. In deze mapping verwijst ServiceRequest.requester naar een PractitionerRole met het specialisme in PractitionerRole.specialty."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.basedOn",
        "comment" : "Equivalent"
      }]
    },
    {
      "id" : "Procedure.category",
      "path" : "Procedure.category",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.VerrichtingCategorie",
        "comment" : "Structuurconversie: codesysteem, code en omschrijving worden samengevoegd tot een Coding binnen Procedure.category. SIM-CSV gebruikt lokale zorgprofielklassen, nl-core-Procedure volgt de preferred binding van nl-core-Procedure aan de Nictiz VerrichtingCategorieCodelijst."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.category",
        "comment" : "Equivalent"
      }]
    },
    {
      "id" : "Procedure.code",
      "path" : "Procedure.code",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.VerrichtingType",
        "comment" : "Structuurconversie: per codesysteem worden systeem, code en omschrijving samengevoegd tot een Coding. Coderingen voor hetzelfde verrichtingsconcept worden opgenomen in één CodeableConcept. Voor NZa-zorgactiviteiten wordt de bronaanduiding NZa in Coding.system weergegeven als https://declaratie.nza.nl/zorgactiviteit."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.code",
        "comment" : "Equivalent"
      }]
    },
    {
      "id" : "Procedure.subject",
      "path" : "Procedure.subject",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.Patient",
        "comment" : "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV wordt gebruikt voor de verwijzing naar de patiënt."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.subject",
        "comment" : "Equivalent"
      }]
    },
    {
      "id" : "Procedure.encounter",
      "path" : "Procedure.encounter",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.Contact",
        "comment" : "Structuurconversie: ContactID en het patiëntidentificatienummer identificeren samen het contact waarnaar Procedure.encounter verwijst."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.encounter",
        "comment" : "Equivalent"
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
        "comment" : "Structuurconversie: bij een verrichting met tijdsduur wordt de werkelijke starttijd vastgelegd in performedPeriod.start. Dateshift volgens de afzonderlijke transformatiespecificatie. 🟠 In nl-core v1.0.0-alpha.2 noemt de omschrijving van performedPeriod.start zowel StartDateTime als ScheduledStartDateTime. De Nictiz-mappingtabel vermeldt bij dit pad alleen Procedure.ScheduledStartDateTime."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.performed[x]:performedPeriod.start",
        "comment" : "Equivalent"
      }]
    },
    {
      "id" : "Procedure.performed[x]:performedPeriod.end",
      "path" : "Procedure.performed[x].end",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.VerrichtingEindDatum",
        "comment" : "Structuurconversie: bij een verrichting met tijdsduur wordt de werkelijke eindtijd vastgelegd in performedPeriod.end. Dateshift volgens de afzonderlijke transformatiespecificatie."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.performed[x]:performedPeriod.end",
        "comment" : "Equivalent"
      }]
    },
    {
      "id" : "Procedure.performer.actor",
      "path" : "Procedure.performer.actor",
      "mapping" : [{
        "identity" : "ProcedureSanFromSIMVerrichting",
        "map" : "SIMVerrichting.UitvoerderSpecialisme",
        "comment" : "Structuurconversie: het SIM-CSV-veld bevat alleen het medisch specialisme van de uitvoerder. FHIR kan ook de individuele uitvoerder identificeren. In deze mapping verwijst Procedure.performer.actor naar een PractitionerRole met het specialisme in PractitionerRole.specialty."
      },
      {
        "identity" : "ProcedureSanToNlCore",
        "map" : "Procedure.performer.actor",
        "comment" : "Equivalent"
      }]
    }]
  }
}

```
