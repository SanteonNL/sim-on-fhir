# QuestionnaireResponse (SAN) - SIM on FHIR v0.1.0-snapshot-f2f42d0

## Resource Profile: QuestionnaireResponse (SAN) 

**Usages:**

* Derived from this Profile: [QuestionnaireResponse (sb-cva)](StructureDefinition-sb-cva-questionnaireresponse.md) and [QuestionnaireResponse (sb-ibd)](StructureDefinition-sb-ibd-questionnaireresponse.md)

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-questionnaireResponse-san.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-questionnaireResponse-san.csv), [Excel](../StructureDefinition-questionnaireResponse-san.xlsx), [Schematron](../StructureDefinition-questionnaireResponse-san.sch) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "questionnaireResponse-san",
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/questionnaireResponse-san",
  "version" : "0.1.0-snapshot-f2f42d0",
  "name" : "QuestionnaireResponseSan",
  "title" : "QuestionnaireResponse (SAN)",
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
  "description" : "Santeon FHIR R4-profiel voor ingevulde vragenlijsten, gebaseerd op het Santeon Informatiemodel (SIMVragenlijstAntwoord) en afgeleid van FHIR R4 QuestionnaireResponse.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "fhirVersion" : "4.0.1",
  "mapping" : [{
    "identity" : "QuestionnaireResponseSanFromSIMVragenlijstAntwoord",
    "uri" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMVragenlijstAntwoord",
    "name" : "SIM Logical Model SIMVragenlijstAntwoord",
    "comment" : "Herkomst van de QuestionnaireResponseSan-elementen in Vragenlijstantwoord (SIMVragenlijstAntwoord), met de conversietoelichting. Afgeleid van SIMVragenlijstAntwoordToFHIR; wijzigingen alleen daar aanbrengen."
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
  }],
  "kind" : "resource",
  "abstract" : false,
  "type" : "QuestionnaireResponse",
  "baseDefinition" : "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse",
  "derivation" : "constraint",
  "differential" : {
    "element" : [{
      "id" : "QuestionnaireResponse",
      "path" : "QuestionnaireResponse"
    },
    {
      "id" : "QuestionnaireResponse.subject",
      "path" : "QuestionnaireResponse.subject",
      "mapping" : [{
        "identity" : "QuestionnaireResponseSanFromSIMVragenlijstAntwoord",
        "map" : "SIMVragenlijstAntwoord.Patient",
        "comment" : "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV wordt gebruikt voor de verwijzing naar de patiënt over wie de antwoorden gaan."
      }]
    },
    {
      "id" : "QuestionnaireResponse.authored",
      "path" : "QuestionnaireResponse.authored",
      "mapping" : [{
        "identity" : "QuestionnaireResponseSanFromSIMVragenlijstAntwoord",
        "map" : "SIMVragenlijstAntwoord.InvulDatumTijd",
        "comment" : "Direct: SIMVragenlijstAntwoord.InvulDatumTijd wordt overgenomen als dit het tijdstip is waarop de antwoorden van de betreffende vragenlijstrespons voor het laatst zijn gewijzigd."
      }]
    },
    {
      "id" : "QuestionnaireResponse.item.answer.value[x]",
      "path" : "QuestionnaireResponse.item.answer.value[x]",
      "slicing" : {
        "discriminator" : [{
          "type" : "type",
          "path" : "$this"
        }],
        "ordered" : false,
        "rules" : "open"
      }
    },
    {
      "id" : "QuestionnaireResponse.item.answer.value[x]:valueQuantity",
      "path" : "QuestionnaireResponse.item.answer.value[x]",
      "sliceName" : "valueQuantity",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Quantity"
      }],
      "mapping" : [{
        "identity" : "QuestionnaireResponseSanFromSIMVragenlijstAntwoord",
        "map" : "SIMVragenlijstAntwoord.AntwoordWaarde",
        "comment" : "Structuurconversie: de numerieke antwoordwaarde uit SIMVragenlijstAntwoord wordt als Quantity vastgelegd bij het item van de bijbehorende vraag."
      }]
    },
    {
      "id" : "QuestionnaireResponse.item.answer.value[x]:valueCoding",
      "path" : "QuestionnaireResponse.item.answer.value[x]",
      "sliceName" : "valueCoding",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Coding"
      }],
      "mapping" : [{
        "identity" : "QuestionnaireResponseSanFromSIMVragenlijstAntwoord",
        "map" : "SIMVragenlijstAntwoord.AntwoordCode",
        "comment" : "Structuurconversie: het gecodeerde antwoord uit SIMVragenlijstAntwoord wordt als Coding vastgelegd bij het item van de bijbehorende vraag."
      }]
    },
    {
      "id" : "QuestionnaireResponse.item.answer.value[x]:valueDateTime",
      "path" : "QuestionnaireResponse.item.answer.value[x]",
      "sliceName" : "valueDateTime",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "dateTime"
      }],
      "mapping" : [{
        "identity" : "QuestionnaireResponseSanFromSIMVragenlijstAntwoord",
        "map" : "SIMVragenlijstAntwoord.AntwoordDatumTijd",
        "comment" : "Structuurconversie: de datum en eventuele tijd uit SIMVragenlijstAntwoord.AntwoordDatumTijd worden als antwoord vastgelegd bij het item van de bijbehorende vraag."
      }]
    }]
  }
}

```
