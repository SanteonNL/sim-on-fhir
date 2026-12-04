# NIHSS totaalscore - SIM on FHIR v0.1.0-snapshot-f0eafeb

## ObservationDefinition: NIHSS totaalscore 

**category**: Survey

**code**: Total score NIH Stroke Scale

**permittedDataType**: Quantity

**preferredReportName**: NIHSS totaalscore

### QuantitativeDetails

| | |
| :--- | :--- |
| - | **Unit** |
| * | score |



## Resource Content

```json
{
  "resourceType" : "ObservationDefinition",
  "id" : "od-nihss-total",
  "category" : [{
    "coding" : [{
      "system" : "http://terminology.hl7.org/CodeSystem/observation-category",
      "code" : "survey"
    }]
  }],
  "code" : {
    "coding" : [{
      "system" : "http://loinc.org",
      "code" : "72089-6",
      "display" : "Total score NIH Stroke Scale"
    }]
  },
  "permittedDataType" : ["Quantity"],
  "preferredReportName" : "NIHSS totaalscore",
  "quantitativeDetails" : {
    "unit" : {
      "coding" : [{
        "system" : "http://unitsofmeasure.org",
        "code" : "{score}",
        "display" : "score"
      }]
    }
  }
}

```
