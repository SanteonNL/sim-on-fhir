# CVA bij volwassenen (Group sb-cva) - SIM on FHIR v0.1.0-snapshot-ebc5df9

## Binary: CVA bij volwassenen (Group sb-cva)

```

{
  "resourceType": "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/data-requirement-definition",
  "id": "sb-cva-group",
  "title": "CVA bij volwassenen (Group sb-cva)",
  "description": "Alle patiënten van 18 jaar of ouder op het moment van aanleveren met een diagnose herseninfarct (ICD-10 I63)\nof hersenbloeding (ICD-10 I61, I62), inclusief subcodes, met een begindatum op of na 01-01-2018.\nIn HipsETL komen de patiënten daarnaast ook uit DBC's neurologie/cardiologie en uit de DASA-registratie; dat is\nin dit voorbeeld weggelaten.",
  "version": "0.1.0",
  "criteria": [
    {
      "resource": "Patient",
      "param": [
        {
          "name": "birthdate",
          "value": "le{today-18y}"
        }
      ]
    },
    {
      "resource": "Condition",
      "param": [
        {
          "name": "code:below",
          "coding": [
            {
              "code": "I61",
              "system": "http://hl7.org/fhir/sid/icd-10-nl",
              "display": "Intracerebrale bloeding"
            },
            {
              "code": "I62",
              "system": "http://hl7.org/fhir/sid/icd-10-nl",
              "display": "Overige niet-traumatische intracraniële bloeding"
            },
            {
              "code": "I63",
              "system": "http://hl7.org/fhir/sid/icd-10-nl",
              "display": "Herseninfarct"
            }
          ]
        },
        {
          "name": "onset-date",
          "value": "ge2018-01-01"
        }
      ]
    }
  ]
}

```



## Resource Binary Content

application/fhir+json:

```
{snip}
```
