# NIHSS bij CVA - SIM on FHIR v0.1.0-snapshot-e3dc7be

## Binary: NIHSS bij CVA

```

{
  "resourceType": "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/data-requirement-definition",
  "id": "cva-nihss",
  "title": "NIHSS bij CVA",
  "description": "NIHSS-totaalscore (ernst van het CVA) vanaf 2018. Bron: HipsETL dataset_sb-cva.yaml, AlgemeneMeting (LOINC 72089-6).",
  "version": "0.1.0",
  "criteria": [
    {
      "resource": "Observation",
      "param": [
        {
          "name": "code",
          "value": "{od:od-nihss-total.code}"
        },
        {
          "name": "date",
          "value": "ge2018-01-01"
        }
      ],
      "element": [
        "code",
        "value[x]",
        "effective[x]",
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
