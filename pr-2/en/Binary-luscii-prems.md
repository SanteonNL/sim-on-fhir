# Luscii PREMs - SIM on FHIR v0.1.0-snapshot-99c2b9f

## Binary: Luscii PREMs

```

{
  "resourceType": "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/data-requirement-definition",
  "id": "luscii-prems",
  "title": "Luscii PREMs",
  "description": "Ingevulde Luscii PREM-vragenlijsten (ervaring met zorg op afstand), vragen IC_000253 t/m IC_000257. De vragenlijst komt uit ART-DECOR; het hele formulier wordt opgevraagd.",
  "version": "0.1.0",
  "criteria": [
    {
      "resource": "QuestionnaireResponse",
      "param": [
        {
          "name": "questionnaire",
          "value": "{q:luscii-prems}"
        },
        {
          "name": "authored",
          "value": "ge2018-01-01"
        }
      ],
      "element": [
        "questionnaire",
        "authored",
        "item",
        "subject"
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
