# QuestionnaireResponse (sb-cva) - SIM on FHIR v0.1.0-snapshot-a762a49

## Resource Profile: QuestionnaireResponse (sb-cva) 

**Usages:**

* This Profile is not used by any profiles in this Specification

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-sb-cva-questionnaireresponse.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-sb-cva-questionnaireresponse.csv), [Excel](../StructureDefinition-sb-cva-questionnaireresponse.xlsx), [Schematron](../StructureDefinition-sb-cva-questionnaireresponse.sch) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "sb-cva-questionnaireresponse",
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/sb-cva-questionnaireresponse",
  "version" : "0.1.0-snapshot-a762a49",
  "name" : "SbCvaQuestionnaireResponse",
  "title" : "QuestionnaireResponse (sb-cva)",
  "status" : "draft",
  "date" : "2026-12-09T10:22:14+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "QuestionnaireResponse as exported in dataset sb-cva: derived from QuestionnaireResponseSan, generated from the data requirements of the dataset. Elements the dataset does not ask for are closed.",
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
  "baseDefinition" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/questionnaireResponse-san",
  "derivation" : "constraint",
  "differential" : {
    "element" : [{
      "id" : "QuestionnaireResponse",
      "path" : "QuestionnaireResponse",
      "constraint" : [{
        "key" : "sb-cva-questionnaireresponse-questionnaire",
        "severity" : "error",
        "human" : "questionnaire is one of: Luscii_PREMs",
        "expression" : "questionnaire = 'http://decor.nictiz.nl/fhir/Questionnaire/2.16.840.1.113883.2.4.3.11.60.124.27.62--20250714064425'",
        "source" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/sb-cva-questionnaireresponse"
      },
      {
        "key" : "sb-cva-questionnaireresponse-luscii-prems",
        "severity" : "error",
        "human" : "every item linkId is an item of Luscii_PREMs",
        "expression" : "questionnaire = 'http://decor.nictiz.nl/fhir/Questionnaire/2.16.840.1.113883.2.4.3.11.60.124.27.62--20250714064425' implies repeat(item | answer.item).linkId.all($this in ('2.16.840.1.113883.2.4.3.11.60.124.2.2359' | '2.16.840.1.113883.2.4.3.11.60.124.2.2362' | '2.16.840.1.113883.2.4.3.11.60.124.2.2363' | '2.16.840.1.113883.2.4.3.11.60.124.2.2363-help' | '2.16.840.1.113883.2.4.3.11.60.124.2.2364' | '2.16.840.1.113883.2.4.3.11.60.124.2.2364-help' | '2.16.840.1.113883.2.4.3.11.60.124.2.2365' | '2.16.840.1.113883.2.4.3.11.60.124.2.2365-help' | '2.16.840.1.113883.2.4.3.11.60.124.2.2360'))",
        "source" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/sb-cva-questionnaireresponse"
      }]
    },
    {
      "id" : "QuestionnaireResponse.basedOn",
      "path" : "QuestionnaireResponse.basedOn",
      "max" : "0"
    },
    {
      "id" : "QuestionnaireResponse.partOf",
      "path" : "QuestionnaireResponse.partOf",
      "max" : "0"
    },
    {
      "id" : "QuestionnaireResponse.questionnaire",
      "path" : "QuestionnaireResponse.questionnaire",
      "min" : 1
    },
    {
      "id" : "QuestionnaireResponse.subject",
      "path" : "QuestionnaireResponse.subject",
      "type" : [{
        "code" : "Reference",
        "targetProfile" : ["https://ig.santeon.nl/sim-on-fhir/StructureDefinition/sb-cva-patient"]
      }]
    },
    {
      "id" : "QuestionnaireResponse.encounter",
      "path" : "QuestionnaireResponse.encounter",
      "max" : "0"
    },
    {
      "id" : "QuestionnaireResponse.author",
      "path" : "QuestionnaireResponse.author",
      "max" : "0"
    },
    {
      "id" : "QuestionnaireResponse.source",
      "path" : "QuestionnaireResponse.source",
      "max" : "0"
    }]
  }
}

```
