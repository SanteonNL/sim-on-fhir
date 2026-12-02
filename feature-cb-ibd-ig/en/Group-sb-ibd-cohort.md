# sb-ibd Group (generated) - SIM on FHIR v0.1.0-snapshot-863601d

## Group: sb-ibd Group (generated)

* Metadata: Type
  * ?: Person
* Metadata: Actual
  * ?: true
* Metadata: Generated using version 0.5.6 of the sample-content-ig Liquid templates



## Resource Content

```json
{
  "resourceType" : "Group",
  "id" : "sb-ibd-cohort",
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
      "expression" : "EpisodeOfCare?type=https://declaratie.nza.nl/zorgtype|11,https://declaratie.nza.nl/zorgtype|21&status=active,finished&date=ge2018-01-01&condition:Condition.code=urn:oid:2.16.840.1.113883.2.4.3.27.15.4.313|922,urn:oid:2.16.840.1.113883.2.4.3.27.15.4.313|923,urn:oid:2.16.840.1.113883.2.4.3.27.15.4.318|601,urn:oid:2.16.840.1.113883.2.4.3.27.15.4.318|602"
    }
  }],
  "type" : "person",
  "actual" : true,
  "name" : "sb-ibd Group"
}

```
