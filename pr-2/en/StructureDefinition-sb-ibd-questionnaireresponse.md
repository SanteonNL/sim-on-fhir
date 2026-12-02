# QuestionnaireResponse (sb-ibd) - SIM on FHIR v0.1.0-snapshot-0e66779

## Resource Profile: QuestionnaireResponse (sb-ibd) 

**Usages:**

* This Profile is not used by any profiles in this Specification

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-sb-ibd-questionnaireresponse.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-sb-ibd-questionnaireresponse.csv), [Excel](../StructureDefinition-sb-ibd-questionnaireresponse.xlsx), [Schematron](../StructureDefinition-sb-ibd-questionnaireresponse.sch) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "sb-ibd-questionnaireresponse",
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/sb-ibd-questionnaireresponse",
  "version" : "0.1.0-snapshot-0e66779",
  "name" : "SbIbdQuestionnaireResponse",
  "title" : "QuestionnaireResponse (sb-ibd)",
  "status" : "draft",
  "date" : "2026-12-02T11:15:07+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "QuestionnaireResponse as exported in dataset sb-ibd: derived from QuestionnaireResponseSan, generated from the data requirements of the dataset. Elements the dataset does not ask for are closed.",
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
        "key" : "sb-ibd-questionnaireresponse-questionnaire",
        "severity" : "error",
        "human" : "questionnaire is one of: Luscii_PREMs",
        "expression" : "questionnaire = 'http://decor.nictiz.nl/fhir/Questionnaire/2.16.840.1.113883.2.4.3.11.60.124.27.62--20250714064425'",
        "source" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/sb-ibd-questionnaireresponse"
      },
      {
        "key" : "sb-ibd-questionnaireresponse-luscii-prems",
        "severity" : "error",
        "human" : "every item linkId is an item of Luscii_PREMs",
        "expression" : "questionnaire = 'http://decor.nictiz.nl/fhir/Questionnaire/2.16.840.1.113883.2.4.3.11.60.124.27.62--20250714064425' implies repeat(item | answer.item).linkId.all($this in ('2.16.840.1.113883.2.4.3.11.60.124.2.2359' | '2.16.840.1.113883.2.4.3.11.60.124.2.2362' | '2.16.840.1.113883.2.4.3.11.60.124.2.2363' | '2.16.840.1.113883.2.4.3.11.60.124.2.2363-help' | '2.16.840.1.113883.2.4.3.11.60.124.2.2364' | '2.16.840.1.113883.2.4.3.11.60.124.2.2364-help' | '2.16.840.1.113883.2.4.3.11.60.124.2.2365' | '2.16.840.1.113883.2.4.3.11.60.124.2.2365-help' | '2.16.840.1.113883.2.4.3.11.60.124.2.2360'))",
        "source" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/sb-ibd-questionnaireresponse"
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
