# sb-cva - SIM on FHIR v0.1.0-snapshot-a762a49

## Binary: sb-cva

```

{
  "resourceType": "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/dataset-definition",
  "id": "sb-cva",
  "title": "sb-cva",
  "description": "Gegevensset voor volwassen patiënten met een herseninfarct of hersenbloeding (CVA): NIHSS, acute verrichtingen en de Luscii PREMs.",
  "version": "0.1.0",
  "group": "sb-cva-group",
  "include": [
    {
      "resource": "Patient",
      "param": [
        {
          "name": "gender",
          "value": "male,female"
        }
      ],
      "element": [
        "gender",
        "birthDate"
      ]
    }
  ],
  "requirement": [
    "cva-nihss",
    "cva-acute-procedures",
    "luscii-prems"
  ]
}

```



## Resource Binary Content

application/fhir+json:

```
{snip}
```
