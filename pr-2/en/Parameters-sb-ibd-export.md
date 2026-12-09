# sb-ibd export parameters (generated) - SIM on FHIR v0.1.0-snapshot-a762a49

## Parameters: sb-ibd export parameters (generated)



## Resource Content

```json
{
  "resourceType" : "Parameters",
  "id" : "sb-ibd-export",
  "parameter" : [{
    "name" : "_type",
    "valueString" : "Procedure,Observation,QuestionnaireResponse"
  },
  {
    "name" : "_typeFilter",
    "valueString" : "Procedure?code=urn:oid:2.16.840.1.113883.2.4.3.27.15.5|034620,urn:oid:2.16.840.1.113883.2.4.3.27.15.5|034686,urn:oid:2.16.840.1.113883.2.4.3.27.15.5|034690,urn:oid:2.16.840.1.113883.2.4.3.27.15.5|035582&date=ge2018-01-01"
  },
  {
    "name" : "_typeFilter",
    "valueString" : "Observation?code=http://loinc.org|38445-3&date=ge2017-10-03"
  },
  {
    "name" : "_typeFilter",
    "valueString" : "QuestionnaireResponse?questionnaire=http://decor.nictiz.nl/fhir/Questionnaire/2.16.840.1.113883.2.4.3.11.60.124.27.62--20250714064425&authored=ge2018-01-01"
  },
  {
    "name" : "_elements",
    "valueString" : "Procedure.identifier,Procedure.code,Procedure.performed[x],Procedure.subject,Procedure.performer,Procedure.basedOn,Observation.identifier,Observation.code,Observation.effective[x],Observation.subject,QuestionnaireResponse.identifier,QuestionnaireResponse.questionnaire,QuestionnaireResponse.authored,QuestionnaireResponse.item,QuestionnaireResponse.subject"
  }]
}

```
