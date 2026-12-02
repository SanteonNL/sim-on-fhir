# De-identification Action Code System - SIM on FHIR v0.1.0-snapshot-99c2b9f

## CodeSystem: De-identification Action Code System 

This Code system is referenced in the definition of the following value sets:

* [De-identification Action Value Set](ValueSet-deidentification-action-vs.md)

-------

 [Description of the above table(s)](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#terminology). 



## Resource Content

```json
{
  "resourceType" : "CodeSystem",
  "id" : "deidentification-action-cs",
  "url" : "https://ig.santeon.nl/sim-on-fhir/CodeSystem/deidentification-action-cs",
  "version" : "0.1.0-snapshot-99c2b9f",
  "name" : "DeidentificationActionCS",
  "title" : "De-identification Action Code System",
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
  "description" : "The transformations a de-identification rule may apply to an element.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "caseSensitive" : true,
  "content" : "complete",
  "count" : 5,
  "concept" : [{
    "code" : "none",
    "display" : "None",
    "definition" : "Export the element unchanged. Requires an exceptionReason."
  },
  {
    "code" : "hash",
    "display" : "Hash",
    "definition" : "Replace the value with an HMAC hash."
  },
  {
    "code" : "shift",
    "display" : "Shift",
    "definition" : "Move a date/dateTime by a per-patient offset."
  },
  {
    "code" : "clamp-age",
    "display" : "Clamp age",
    "definition" : "Bound the age implied by a birth date to a range."
  },
  {
    "code" : "first-of-month",
    "display" : "First of month",
    "definition" : "Floor a date to the first day of its month."
  }]
}

```
