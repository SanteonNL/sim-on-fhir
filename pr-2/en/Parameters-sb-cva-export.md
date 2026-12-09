# sb-cva export parameters (generated) - SIM on FHIR v0.1.0-snapshot-a762a49

## Parameters: sb-cva export parameters (generated)



## Resource Content

```json
{
  "resourceType" : "Parameters",
  "id" : "sb-cva-export",
  "parameter" : [{
    "name" : "_type",
    "valueString" : "Observation,Procedure,QuestionnaireResponse,Patient"
  },
  {
    "name" : "_typeFilter",
    "valueString" : "Observation?code=http://loinc.org|72089-6&date=ge2018-01-01"
  },
  {
    "name" : "_typeFilter",
    "valueString" : "Procedure?code=http://snomed.info/sct|410024004,http://snomed.info/sct|582101000119108,http://snomed.info/sct|433111008,http://snomed.info/sct|417986000,http://snomed.info/sct|417936006,http://snomed.info/sct|77381000146102,http://snomed.info/sct|397046001,http://snomed.info/sct|43748006&date=ge2018-01-01"
  },
  {
    "name" : "_typeFilter",
    "valueString" : "QuestionnaireResponse?questionnaire=http://decor.nictiz.nl/fhir/Questionnaire/2.16.840.1.113883.2.4.3.11.60.124.27.62--20250714064425&authored=ge2018-01-01"
  },
  {
    "name" : "_typeFilter",
    "valueString" : "Patient?gender=male,female"
  },
  {
    "name" : "_elements",
    "valueString" : "Observation.identifier,Observation.code,Observation.value[x],Observation.effective[x],Observation.subject,Procedure.identifier,Procedure.code,Procedure.performed[x],Procedure.subject,QuestionnaireResponse.identifier,QuestionnaireResponse.questionnaire,QuestionnaireResponse.authored,QuestionnaireResponse.item,QuestionnaireResponse.subject,Patient.identifier,Patient.gender,Patient.birthDate"
  }]
}

```
