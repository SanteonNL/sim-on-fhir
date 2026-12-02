# Luscii_PREMs - SIM on FHIR v0.1.0-snapshot-e3dc7be

## Questionnaire: Luscii_PREMs 

*  [Tree view](#tabs-tree) 
*  [Sample Rendering](#tabs-sample) 
*  [Form Logic](#tabs-logic) 

### Contained resources

### Test this Questionnaire

### Responses for this Questionnaire

There are currently no QuestionnaireResponse instances for this Questionnaire defined in this IG.



## Resource Content

```json
{
  "resourceType" : "Questionnaire",
  "id" : "2.16.840.1.113883.2.4.3.11.60.124.27.62--20250714064425",
  "meta" : {
    "lastUpdated" : "2025-07-14T07:32:26Z",
    "tag" : [{
      "system" : "http://hl7.org/fhir/FHIR-version",
      "code" : "4.0.1"
    }]
  },
  "language" : "nl-NL",
  "contained" : [{
    "resourceType" : "ValueSet",
    "id" : "vs-2bcaf202-4482-423a-8af2-024482423a77",
    "meta" : {
      "lastUpdated" : "2024-09-10T08:42:27Z",
      "profile" : ["http://hl7.org/fhir/StructureDefinition/shareablevalueset"],
      "tag" : [{
        "system" : "http://hl7.org/fhir/FHIR-version",
        "code" : "4.0.1"
      }]
    },
    "extension" : [{
      "url" : "http://hl7.org/fhir/StructureDefinition/web-source",
      "valueUrl" : "http://decor.nictiz.nl/decor/services/RetrieveValueSet?prefix=san-gen-&version=&id=2.16.840.1.113883.2.4.3.11.60.124.11.131&effectiveDate=2024-09-10T07:53:07"
    },
    {
      "url" : "http://hl7.org/fhir/StructureDefinition/resource-effectivePeriod",
      "valuePeriod" : {
        "start" : "2024-09-10T07:53:07Z"
      }
    }],
    "url" : "http://decor.nictiz.nl/fhir/ValueSet/2.16.840.1.113883.2.4.3.11.60.124.11.131--20240910075307",
    "identifier" : [{
      "use" : "official",
      "system" : "urn:ietf:rfc:3986",
      "value" : "urn:oid:2.16.840.1.113883.2.4.3.11.60.124.11.131"
    }],
    "version" : "1.0.0",
    "name" : "Luscii_PREMs_AL_01",
    "title" : "Luscii_PREMs_AL_01",
    "status" : "draft",
    "experimental" : false,
    "date" : "2024-09-10T08:42:27Z",
    "publisher" : "Santeon",
    "contact" : [{
      "name" : "Santeon",
      "telecom" : [{
        "system" : "email",
        "value" : "j.hendrikx@santeon.nl"
      }]
    }],
    "description" : "Luscii\\_PREMs\\_AL\\_01",
    "immutable" : false,
    "compose" : {
      "include" : [{
        "system" : "https://santeon.nl/sct",
        "concept" : [{
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 1
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 1
          }],
          "code" : "AC_000259",
          "display" : "1 Erg slecht"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 2
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 2
          }],
          "code" : "AC_000088",
          "display" : "2"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 3
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 3
          }],
          "code" : "AC_000089",
          "display" : "3"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 4
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 4
          }],
          "code" : "AC_000090",
          "display" : "4"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 5
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 5
          }],
          "code" : "AC_000254",
          "display" : "5 Erg goed"
        }]
      }]
    },
    "expansion" : {
      "extension" : [{
        "extension" : [{
          "url" : "code",
          "valueCode" : "itemWeight"
        },
        {
          "url" : "uri",
          "valueUri" : "http://hl7.org/fhir/concept-properties#itemWeight"
        }],
        "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.property"
      }],
      "identifier" : "urn:uuid:589f1460-5bf3-4c3a-9f14-605bf3ac3a88",
      "timestamp" : "2026-11-23T12:57:26.938Z",
      "total" : 5,
      "contains" : [{
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 1
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000259",
        "display" : "1 Erg slecht",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "1 Erg slecht"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 2
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000088",
        "display" : "2",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "2"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 3
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000089",
        "display" : "3",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "3"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 4
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000090",
        "display" : "4",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "4"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 5
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000254",
        "display" : "5 Erg goed",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "5 Erg goed"
        }]
      }]
    }
  },
  {
    "resourceType" : "ValueSet",
    "id" : "vs-b40c81d2-7947-48c2-8c81-d2794748c21f",
    "meta" : {
      "lastUpdated" : "2024-09-10T08:42:36Z",
      "profile" : ["http://hl7.org/fhir/StructureDefinition/shareablevalueset"],
      "tag" : [{
        "system" : "http://hl7.org/fhir/FHIR-version",
        "code" : "4.0.1"
      }]
    },
    "extension" : [{
      "url" : "http://hl7.org/fhir/StructureDefinition/web-source",
      "valueUrl" : "http://decor.nictiz.nl/decor/services/RetrieveValueSet?prefix=san-gen-&version=&id=2.16.840.1.113883.2.4.3.11.60.124.11.132&effectiveDate=2024-09-10T07:56:03"
    },
    {
      "url" : "http://hl7.org/fhir/StructureDefinition/resource-effectivePeriod",
      "valuePeriod" : {
        "start" : "2024-09-10T07:56:03Z"
      }
    }],
    "url" : "http://decor.nictiz.nl/fhir/ValueSet/2.16.840.1.113883.2.4.3.11.60.124.11.132--20240910075603",
    "identifier" : [{
      "use" : "official",
      "system" : "urn:ietf:rfc:3986",
      "value" : "urn:oid:2.16.840.1.113883.2.4.3.11.60.124.11.132"
    }],
    "version" : "1.0.0",
    "name" : "Luscii_PREMs_AL_02",
    "title" : "Luscii_PREMs_AL_02",
    "status" : "draft",
    "experimental" : false,
    "date" : "2024-09-10T08:42:36Z",
    "publisher" : "Santeon",
    "contact" : [{
      "name" : "Santeon",
      "telecom" : [{
        "system" : "email",
        "value" : "j.hendrikx@santeon.nl"
      }]
    }],
    "description" : "Luscii\\_PREMs\\_AL\\_02",
    "immutable" : false,
    "compose" : {
      "include" : [{
        "system" : "https://santeon.nl/sct",
        "concept" : [{
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 0
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 0
          }],
          "code" : "AC_000255",
          "display" : "0 Zeer onwaarschijnlijk"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 1
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 1
          }],
          "code" : "AC_000087",
          "display" : "1"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 2
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 2
          }],
          "code" : "AC_000088",
          "display" : "2"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 3
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 3
          }],
          "code" : "AC_000089",
          "display" : "3"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 4
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 4
          }],
          "code" : "AC_000090",
          "display" : "4"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 5
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 5
          }],
          "code" : "AC_000091",
          "display" : "5"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 6
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 6
          }],
          "code" : "AC_000092",
          "display" : "6"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 7
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 7
          }],
          "code" : "AC_000093",
          "display" : "7"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 8
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 8
          }],
          "code" : "AC_000094",
          "display" : "8"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 9
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 9
          }],
          "code" : "AC_000095",
          "display" : "9"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 10
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 10
          }],
          "code" : "AC_000256",
          "display" : "10 Zeer waarschijnlijk"
        }]
      }]
    },
    "expansion" : {
      "extension" : [{
        "extension" : [{
          "url" : "code",
          "valueCode" : "itemWeight"
        },
        {
          "url" : "uri",
          "valueUri" : "http://hl7.org/fhir/concept-properties#itemWeight"
        }],
        "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.property"
      }],
      "identifier" : "urn:uuid:8bd02387-c47d-47f2-9023-87c47d97f2e4",
      "timestamp" : "2026-11-23T12:57:26.938Z",
      "total" : 11,
      "contains" : [{
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 0
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000255",
        "display" : "0 Zeer onwaarschijnlijk",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "0 Zeer onwaarschijnlijk"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 1
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000087",
        "display" : "1",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "1"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 2
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000088",
        "display" : "2",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "2"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 3
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000089",
        "display" : "3",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "3"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 4
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000090",
        "display" : "4",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "4"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 5
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000091",
        "display" : "5",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "5"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 6
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000092",
        "display" : "6",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "6"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 7
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000093",
        "display" : "7",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "7"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 8
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000094",
        "display" : "8",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "8"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 9
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000095",
        "display" : "9",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "9"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 10
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000256",
        "display" : "10 Zeer waarschijnlijk",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "10 Zeer waarschijnlijk "
        }]
      }]
    }
  },
  {
    "resourceType" : "ValueSet",
    "id" : "vs-4a411563-2520-4343-8115-6325207343ce",
    "meta" : {
      "lastUpdated" : "2024-09-10T08:42:44Z",
      "profile" : ["http://hl7.org/fhir/StructureDefinition/shareablevalueset"],
      "tag" : [{
        "system" : "http://hl7.org/fhir/FHIR-version",
        "code" : "4.0.1"
      }]
    },
    "extension" : [{
      "url" : "http://hl7.org/fhir/StructureDefinition/web-source",
      "valueUrl" : "http://decor.nictiz.nl/decor/services/RetrieveValueSet?prefix=san-gen-&version=&id=2.16.840.1.113883.2.4.3.11.60.124.11.133&effectiveDate=2024-09-10T07:59:46"
    },
    {
      "url" : "http://hl7.org/fhir/StructureDefinition/resource-effectivePeriod",
      "valuePeriod" : {
        "start" : "2024-09-10T07:59:46Z"
      }
    }],
    "url" : "http://decor.nictiz.nl/fhir/ValueSet/2.16.840.1.113883.2.4.3.11.60.124.11.133--20240910075946",
    "identifier" : [{
      "use" : "official",
      "system" : "urn:ietf:rfc:3986",
      "value" : "urn:oid:2.16.840.1.113883.2.4.3.11.60.124.11.133"
    }],
    "version" : "1.0.0",
    "name" : "Luscii_PREMs_AL_03",
    "title" : "Luscii_PREMs_AL_03",
    "status" : "draft",
    "experimental" : false,
    "date" : "2024-09-10T08:42:44Z",
    "publisher" : "Santeon",
    "contact" : [{
      "name" : "Santeon",
      "telecom" : [{
        "system" : "email",
        "value" : "j.hendrikx@santeon.nl"
      }]
    }],
    "description" : "Luscii\\_PREMs\\_AL\\_03",
    "immutable" : false,
    "compose" : {
      "include" : [{
        "system" : "https://santeon.nl/sct",
        "concept" : [{
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 1
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 1
          }],
          "code" : "AC_000257",
          "display" : "1 Sterk oneens"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 2
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 2
          }],
          "code" : "AC_000088",
          "display" : "2"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 3
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 3
          }],
          "code" : "AC_000089",
          "display" : "3"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 4
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 4
          }],
          "code" : "AC_000090",
          "display" : "4"
        },
        {
          "extension" : [{
            "url" : "http://hl7.org/fhir/StructureDefinition/ordinalValue",
            "valueDecimal" : 5
          },
          {
            "url" : "http://hl7.org/fhir/StructureDefinition/itemWeight",
            "valueDecimal" : 5
          }],
          "code" : "AC_000258",
          "display" : "5 Sterk mee eens"
        }]
      }]
    },
    "expansion" : {
      "extension" : [{
        "extension" : [{
          "url" : "code",
          "valueCode" : "itemWeight"
        },
        {
          "url" : "uri",
          "valueUri" : "http://hl7.org/fhir/concept-properties#itemWeight"
        }],
        "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.property"
      }],
      "identifier" : "urn:uuid:66168908-14a7-42fa-9689-0814a7a2faaf",
      "timestamp" : "2026-11-23T12:57:26.938Z",
      "total" : 5,
      "contains" : [{
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 1
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000257",
        "display" : "1 Sterk oneens",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "1 Sterk oneens"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 2
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000088",
        "display" : "2",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "2"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 3
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000089",
        "display" : "3",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "3"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 4
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000090",
        "display" : "4",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "4"
        }]
      },
      {
        "extension" : [{
          "extension" : [{
            "url" : "code",
            "valueCode" : "itemWeight"
          },
          {
            "url" : "value",
            "valueDecimal" : 5
          }],
          "url" : "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
        }],
        "system" : "https://santeon.nl/sct",
        "code" : "AC_000258",
        "display" : "5 Sterk mee eens",
        "designation" : [{
          "language" : "nl-NL",
          "use" : {
            "system" : "http://snomed.info/sct",
            "code" : "900000000000003001",
            "display" : "Fully specified name"
          },
          "value" : "5 Sterk mee eens"
        }]
      }]
    }
  }],
  "extension" : [{
    "url" : "http://hl7.org/fhir/StructureDefinition/web-source",
    "valueUrl" : "http://decor.nictiz.nl/decor/services/RetrieveQuestionnaire?prefix=san-gen-&version=&id=2.16.840.1.113883.2.4.3.11.60.124.27.62&effectiveDate=2025-07-14T06:44:25&format=html"
  },
  {
    "url" : "http://hl7.org/fhir/uv/sdc/StructureDefinition/sdc-questionnaire-preferredTerminologyServer",
    "valueUrl" : "https://decor.nictiz.nl/fhir/4.0/public"
  }],
  "url" : "http://decor.nictiz.nl/fhir/Questionnaire/2.16.840.1.113883.2.4.3.11.60.124.27.62--20250714064425",
  "identifier" : [{
    "system" : "urn:ietf:rfc:3986",
    "value" : "urn:oid:2.16.840.1.113883.2.4.3.11.60.124.27.62"
  }],
  "version" : "0.1.0-snapshot-e3dc7be",
  "name" : "Luscii_PREMs",
  "title" : "Luscii_PREMs",
  "status" : "draft",
  "experimental" : false,
  "date" : "2025-07-14T07:32:26Z",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "Luscii\\_PREMs",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "effectivePeriod" : {
    "start" : "2025-07-14T06:44:25Z"
  },
  "code" : [{
    "system" : "https://santeon.nl/sct",
    "code" : "QC_000020",
    "display" : "Luscii_PREMs"
  }],
  "item" : [{
    "extension" : [{
      "url" : "http://hl7.org/fhir/StructureDefinition/questionnaire-hidden",
      "valueBoolean" : false
    }],
    "linkId" : "2.16.840.1.113883.2.4.3.11.60.124.2.2359",
    "code" : [{
      "system" : "https://santeon.nl/sct",
      "code" : "IC_000253",
      "display" : "Hoe ervaar je deze vorm van begeleiding in het algemeen?"
    }],
    "text" : "Hoe ervaar je deze vorm van begeleiding in het algemeen?",
    "type" : "choice",
    "enableBehavior" : "all",
    "required" : false,
    "repeats" : false,
    "readOnly" : false,
    "answerValueSet" : "#vs-2bcaf202-4482-423a-8af2-024482423a77"
  },
  {
    "extension" : [{
      "url" : "http://hl7.org/fhir/StructureDefinition/questionnaire-hidden",
      "valueBoolean" : false
    }],
    "linkId" : "2.16.840.1.113883.2.4.3.11.60.124.2.2362",
    "code" : [{
      "system" : "https://santeon.nl/sct",
      "code" : "IC_000254",
      "display" : "Hoe waarschijnlijk is het dat je zorg op afstand met deze app zou aanbevelen aan andere patiënten?"
    }],
    "text" : "Hoe waarschijnlijk is het dat je zorg op afstand met deze app zou aanbevelen aan andere patiënten?",
    "type" : "choice",
    "enableBehavior" : "all",
    "required" : false,
    "repeats" : false,
    "readOnly" : false,
    "answerValueSet" : "#vs-b40c81d2-7947-48c2-8c81-d2794748c21f"
  },
  {
    "extension" : [{
      "url" : "http://hl7.org/fhir/StructureDefinition/questionnaire-hidden",
      "valueBoolean" : false
    }],
    "linkId" : "2.16.840.1.113883.2.4.3.11.60.124.2.2363",
    "code" : [{
      "system" : "https://santeon.nl/sct",
      "code" : "IC_000255",
      "display" : "Door zorg op afstand met deze app voel ik mij veiliger."
    }],
    "text" : "Door zorg op afstand met deze app voel ik mij veiliger.",
    "type" : "choice",
    "enableBehavior" : "all",
    "required" : false,
    "repeats" : false,
    "readOnly" : false,
    "answerValueSet" : "#vs-4a411563-2520-4343-8115-6325207343ce",
    "item" : [{
      "extension" : [{
        "url" : "http://hl7.org/fhir/StructureDefinition/questionnaire-itemControl",
        "valueCodeableConcept" : {
          "coding" : [{
            "system" : "http://hl7.org/fhir/questionnaire-item-control",
            "code" : "help",
            "display" : "Help-Button"
          }],
          "text" : "Help-Button"
        }
      }],
      "linkId" : "2.16.840.1.113883.2.4.3.11.60.124.2.2363-help",
      "text" : "Door zorg op afstand met deze app voel ik mij veiliger.",
      "_text" : {
        "extension" : [{
          "url" : "http://hl7.org/fhir/StructureDefinition/rendering-markdown",
          "valueMarkdown" : "Door zorg op afstand met deze app voel ik mij veiliger."
        }]
      },
      "type" : "display"
    }]
  },
  {
    "extension" : [{
      "url" : "http://hl7.org/fhir/StructureDefinition/questionnaire-hidden",
      "valueBoolean" : false
    }],
    "linkId" : "2.16.840.1.113883.2.4.3.11.60.124.2.2364",
    "code" : [{
      "system" : "https://santeon.nl/sct",
      "code" : "IC_000256",
      "display" : "Dankzij deze vorm van telebegeleiding hoef ik minder vaak naar het ziekenhuis of de huisarts."
    }],
    "text" : "Dankzij deze vorm van telebegeleiding hoef ik minder vaak naar het ziekenhuis of de huisarts.",
    "type" : "choice",
    "enableBehavior" : "all",
    "required" : false,
    "repeats" : false,
    "readOnly" : false,
    "answerValueSet" : "#vs-4a411563-2520-4343-8115-6325207343ce",
    "item" : [{
      "extension" : [{
        "url" : "http://hl7.org/fhir/StructureDefinition/questionnaire-itemControl",
        "valueCodeableConcept" : {
          "coding" : [{
            "system" : "http://hl7.org/fhir/questionnaire-item-control",
            "code" : "help",
            "display" : "Help-Button"
          }],
          "text" : "Help-Button"
        }
      }],
      "linkId" : "2.16.840.1.113883.2.4.3.11.60.124.2.2364-help",
      "text" : "Dankzij deze vorm van telebegeleiding hoef ik minder vaak naar het ziekenhuis of de huisarts.",
      "_text" : {
        "extension" : [{
          "url" : "http://hl7.org/fhir/StructureDefinition/rendering-markdown",
          "valueMarkdown" : "Dankzij deze vorm van telebegeleiding hoef ik minder vaak naar het ziekenhuis of de huisarts."
        }]
      },
      "type" : "display"
    }]
  },
  {
    "extension" : [{
      "url" : "http://hl7.org/fhir/StructureDefinition/questionnaire-hidden",
      "valueBoolean" : false
    }],
    "linkId" : "2.16.840.1.113883.2.4.3.11.60.124.2.2365",
    "code" : [{
      "system" : "https://santeon.nl/sct",
      "code" : "IC_000257",
      "display" : "Door zorg op afstand met deze app weet ik beter wat ik kan doen als het wat minder gaat."
    }],
    "text" : "Door zorg op afstand met deze app weet ik beter wat ik kan doen als het wat minder gaat.",
    "type" : "choice",
    "enableBehavior" : "all",
    "required" : false,
    "repeats" : false,
    "readOnly" : false,
    "answerValueSet" : "#vs-4a411563-2520-4343-8115-6325207343ce",
    "item" : [{
      "extension" : [{
        "url" : "http://hl7.org/fhir/StructureDefinition/questionnaire-itemControl",
        "valueCodeableConcept" : {
          "coding" : [{
            "system" : "http://hl7.org/fhir/questionnaire-item-control",
            "code" : "help",
            "display" : "Help-Button"
          }],
          "text" : "Help-Button"
        }
      }],
      "linkId" : "2.16.840.1.113883.2.4.3.11.60.124.2.2365-help",
      "text" : "Door zorg op afstand met deze app weet ik beter wat ik kan doen als het wat minder gaat.",
      "_text" : {
        "extension" : [{
          "url" : "http://hl7.org/fhir/StructureDefinition/rendering-markdown",
          "valueMarkdown" : "Door zorg op afstand met deze app weet ik beter wat ik kan doen als het wat minder gaat."
        }]
      },
      "type" : "display"
    }]
  },
  {
    "extension" : [{
      "url" : "http://hl7.org/fhir/StructureDefinition/questionnaire-hidden",
      "valueBoolean" : false
    }],
    "linkId" : "2.16.840.1.113883.2.4.3.11.60.124.2.2360",
    "code" : [{
      "system" : "https://santeon.nl/sct",
      "code" : "QC_000020",
      "display" : "Luscii_PREMs"
    }],
    "text" : "MetaData",
    "type" : "group",
    "enableBehavior" : "all",
    "required" : false,
    "repeats" : false,
    "readOnly" : false
  }]
}

```
