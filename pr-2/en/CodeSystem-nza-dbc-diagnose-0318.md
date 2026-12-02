# DBC-diagnosen specialisme 0318 (NZa), fragment - SIM on FHIR v0.1.0-snapshot-99c2b9f

## CodeSystem: DBC-diagnosen specialisme 0318 (NZa), fragment 

This Code system is referenced in the definition of the following value sets:

* This CodeSystem is not used here; it may be used elsewhere (e.g. specifications and/or implementations that use this content)

-------

 [Description of the above table(s)](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#terminology). 



## Resource Content

```json
{
  "resourceType" : "CodeSystem",
  "id" : "nza-dbc-diagnose-0318",
  "url" : "urn:oid:2.16.840.1.113883.2.4.3.27.15.4.318",
  "version" : "0.1.0-snapshot-99c2b9f",
  "name" : "NzaDbcDiagnose0318",
  "title" : "DBC-diagnosen specialisme 0318 (NZa), fragment",
  "status" : "active",
  "experimental" : false,
  "date" : "2026-12-02T10:08:30+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "DBC-diagnosen specialisme 0318 uit het NZa dbc-pakket, bestand '20260101 Elektronische Typeringslijst v20250501.csv' (PUC_789350_22). Omgezet door _syncDefinitions.py. De OID is een aanname. Alleen de codes die de definities gebruiken.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "caseSensitive" : true,
  "content" : "fragment",
  "count" : 2,
  "property" : [{
    "code" : "effectiveDate",
    "uri" : "http://hl7.org/fhir/concept-properties#effectiveDate",
    "description" : "Eerste ingangsdatum van de code in de NZa-tabel",
    "type" : "dateTime"
  },
  {
    "code" : "retirementDate",
    "uri" : "http://hl7.org/fhir/concept-properties#retirementDate",
    "description" : "Laatste afloopdatum van de code in de NZa-tabel (ontbreekt: nog geldig)",
    "type" : "dateTime"
  },
  {
    "code" : "status",
    "uri" : "http://hl7.org/fhir/concept-properties#status",
    "description" : "active of retired, op de dag van omzetten",
    "type" : "code"
  }],
  "concept" : [{
    "code" : "601",
    "display" : "Morbus Crohn",
    "designation" : [{
      "use" : {
        "display" : "eerdere NZa-omschrijving"
      },
      "value" : "m. Crohn"
    }],
    "property" : [{
      "code" : "effectiveDate",
      "valueDateTime" : "2002-04-01"
    },
    {
      "code" : "status",
      "valueCode" : "active"
    }]
  },
  {
    "code" : "602",
    "display" : "Colitis ulcerosa",
    "designation" : [{
      "use" : {
        "display" : "eerdere NZa-omschrijving"
      },
      "value" : "colitis ulcerosa*"
    }],
    "property" : [{
      "code" : "effectiveDate",
      "valueDateTime" : "2002-04-01"
    },
    {
      "code" : "status",
      "valueCode" : "active"
    }]
  }]
}

```
