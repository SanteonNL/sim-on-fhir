# Dataset definition (model) - SIM on FHIR v0.1.0-snapshot-e8e894c

## Logical Model: Dataset definition (model) 

**Usages:**

* This Logical Model is not used by any profiles in this Specification

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-dataset-definition.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-dataset-definition.csv), [Excel](../StructureDefinition-dataset-definition.xlsx) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "dataset-definition",
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/dataset-definition",
  "version" : "0.1.0-snapshot-e8e894c",
  "name" : "DatasetDefinition",
  "title" : "Dataset definition (model)",
  "status" : "draft",
  "date" : "2026-12-04T12:01:34+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "One dataset (for example sb-ibd or sb-copd): the data requirement that selects the\npatients of the Group, and the data requirements whose data the export releases. The\ngenerator resolves a dataset into a `Group` (the criteria of the group requirement as\nbulk-data `member-filter`s), a `Parameters`\n(`_type`, `_typeFilter`, `_elements`) and one profile per resource type (derived from\nthe SAN profile), and renders the whole definition as a readable page.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "fhirVersion" : "4.0.1",
  "kind" : "logical",
  "abstract" : false,
  "type" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/dataset-definition",
  "baseDefinition" : "http://hl7.org/fhir/StructureDefinition/Base",
  "derivation" : "specialization",
  "differential" : {
    "element" : [{
      "id" : "dataset-definition",
      "path" : "dataset-definition",
      "short" : "Dataset definition (model)",
      "definition" : "One dataset (for example sb-ibd or sb-copd): the data requirement that selects the\npatients of the Group, and the data requirements whose data the export releases. The\ngenerator resolves a dataset into a `Group` (the criteria of the group requirement as\nbulk-data `member-filter`s), a `Parameters`\n(`_type`, `_typeFilter`, `_elements`) and one profile per resource type (derived from\nthe SAN profile), and renders the whole definition as a readable page."
    },
    {
      "id" : "dataset-definition.id",
      "path" : "dataset-definition.id",
      "short" : "Dataset identifier, e.g. 'sb-ibd'. Prefixes the generated Group, Parameters and profiles.",
      "definition" : "Dataset identifier, e.g. 'sb-ibd'. Prefixes the generated Group, Parameters and profiles.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "dataset-definition.version",
      "path" : "dataset-definition.version",
      "short" : "Semantic version of this dataset definition.",
      "definition" : "Semantic version of this dataset definition.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "dataset-definition.title",
      "path" : "dataset-definition.title",
      "short" : "Human-readable name.",
      "definition" : "Human-readable name.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "dataset-definition.description",
      "path" : "dataset-definition.description",
      "short" : "What the dataset is for.",
      "definition" : "What the dataset is for.",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "markdown"
      }]
    },
    {
      "id" : "dataset-definition.group",
      "path" : "dataset-definition.group",
      "short" : "Id of the DataRequirementDefinition that selects who is in the Group. Each of its criteria becomes a member-filter (a patient must satisfy every criterion); its description and postFilters describe the Group. Its elements are not used.",
      "definition" : "Id of the DataRequirementDefinition that selects who is in the Group. Each of its criteria becomes a member-filter (a patient must satisfy every criterion); its description and postFilters describe the Group. Its elements are not used.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "dataset-definition.requirement",
      "path" : "dataset-definition.requirement",
      "short" : "Id of a DataRequirementDefinition whose data the export releases.",
      "definition" : "Id of a DataRequirementDefinition whose data the export releases.",
      "min" : 1,
      "max" : "*",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "dataset-definition.include",
      "path" : "dataset-definition.include",
      "short" : "Data the dataset releases that does not belong to any data requirement, for example the Patient model with a filter on gender. Same shape as a requirement criterion.",
      "definition" : "Data the dataset releases that does not belong to any data requirement, for example the Patient model with a filter on gender. Same shape as a requirement criterion.",
      "min" : 0,
      "max" : "*",
      "type" : [{
        "code" : "BackboneElement"
      }]
    },
    {
      "id" : "dataset-definition.include.resource",
      "path" : "dataset-definition.include.resource",
      "short" : "FHIR resource type.",
      "definition" : "FHIR resource type.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "code"
      }]
    },
    {
      "id" : "dataset-definition.include.param",
      "path" : "dataset-definition.include.param",
      "short" : "A FHIR search parameter.",
      "definition" : "A FHIR search parameter.",
      "min" : 0,
      "max" : "*",
      "type" : [{
        "code" : "BackboneElement"
      }]
    },
    {
      "id" : "dataset-definition.include.param.name",
      "path" : "dataset-definition.include.param.name",
      "short" : "Search parameter name including modifier.",
      "definition" : "Search parameter name including modifier.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "dataset-definition.include.param.value",
      "path" : "dataset-definition.include.param.value",
      "short" : "Search value; same reference syntax as in a data requirement. Either value or coding.",
      "definition" : "Search value; same reference syntax as in a data requirement. Either value or coding.",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "dataset-definition.include.param.coding",
      "path" : "dataset-definition.include.param.coding",
      "short" : "Codes with their display instead of a value, as in a data requirement.",
      "definition" : "Codes with their display instead of a value, as in a data requirement.",
      "min" : 0,
      "max" : "*",
      "type" : [{
        "code" : "Coding"
      }]
    },
    {
      "id" : "dataset-definition.include.element",
      "path" : "dataset-definition.include.element",
      "short" : "Elements of the resource that must be released, as ElementName. Drives _elements and bounds the generated profile.",
      "definition" : "Elements of the resource that must be released, as ElementName. Drives _elements and bounds the generated profile.",
      "min" : 0,
      "max" : "*",
      "type" : [{
        "code" : "string"
      }]
    }]
  }
}

```
