# sb-cva Group (generated) - SIM on FHIR v0.1.0-snapshot-a762a49

## Group: sb-cva Group (generated)

* Metadata: Type
  * ?: Person
* Metadata: Actual
  * ?: true
* Metadata: Generated using version 0.5.6 of the sample-content-ig Liquid templates



## Resource Content

```json
{
  "resourceType" : "Group",
  "id" : "sb-cva-cohort",
  "modifierExtension" : [{
    "url" : "http://hl7.org/fhir/uv/bulkdata/StructureDefinition/member-filter",
    "valueExpression" : {
      "language" : "application/x-fhir-query",
      "expression" : "Patient?birthdate=le{today-18y}"
    }
  },
  {
    "url" : "http://hl7.org/fhir/uv/bulkdata/StructureDefinition/member-filter",
    "valueExpression" : {
      "language" : "application/x-fhir-query",
      "expression" : "Condition?code:below=http://hl7.org/fhir/sid/icd-10-nl|I61,http://hl7.org/fhir/sid/icd-10-nl|I62,http://hl7.org/fhir/sid/icd-10-nl|I63&onset-date=ge2018-01-01"
    }
  }],
  "type" : "person",
  "actual" : true,
  "name" : "sb-cva Group"
}

```
