# Data requirement (model) - SIM on FHIR v0.1.0-snapshot-03c1ce9

## Logical Model: Data requirement (model) 

**Usages:**

* This Logical Model is not used by any profiles in this Specification

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-data-requirement-definition.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-data-requirement-definition.csv), [Excel](../StructureDefinition-data-requirement-definition.xlsx) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "data-requirement-definition",
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/data-requirement-definition",
  "version" : "0.1.0-snapshot-03c1ce9",
  "name" : "DataRequirementDefinition",
  "title" : "Data requirement (model)",
  "status" : "draft",
  "date" : "2026-12-09T10:38:17+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "The data a use (a KPI, a questionnaire, an analysis) needs, expressed as a list of\nFHIR search criteria and the elements to release. The data requirements of a dataset\ndetermine its profiles: the generated profiles accept exactly the codes and elements\nthey ask for, and the generated export request selects exactly the records they\nfilter on. Every element asked for must be allowed by the hand-written SAN profile\nthe generated profile derives from; the generator warns when it is not.\n\n**Parameter values** are FHIR search values and may contain references that the\ngenerator resolves:\n\n| Reference | Resolves to |\n|---|---|\n| `{vs:<id>}` | canonical URL of the ValueSet with that id |\n| `{od:<id>.code}` | `system|code` token(s) of the ObservationDefinition's code |\n| `{od:<id>.unit}` | `system|code` of the ObservationDefinition's quantitative unit |\n| `{od:<id>.valid}` | canonical URL of the ObservationDefinition's valid coded value set |\n| `{vs:<canonical URL>}` | a ValueSet maintained elsewhere (for example ART-DECOR), referenced by canonical |\n\nA value may also be a literal: `code:in=<canonical URL>` names an external value set, and\n`type=system|code,system|code` lists codes inline. Literal codes on a `code` parameter of a\nrequirement criterion are added to the generated code value set.\n\nAnything else in curly braces, such as `{period.start}`, is a placeholder that\nthe exporter fills in at run time.",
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
  "type" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/data-requirement-definition",
  "baseDefinition" : "http://hl7.org/fhir/StructureDefinition/Base",
  "derivation" : "specialization",
  "differential" : {
    "element" : [{
      "id" : "data-requirement-definition",
      "path" : "data-requirement-definition",
      "short" : "Data requirement (model)",
      "definition" : "The data a use (a KPI, a questionnaire, an analysis) needs, expressed as a list of\nFHIR search criteria and the elements to release. The data requirements of a dataset\ndetermine its profiles: the generated profiles accept exactly the codes and elements\nthey ask for, and the generated export request selects exactly the records they\nfilter on. Every element asked for must be allowed by the hand-written SAN profile\nthe generated profile derives from; the generator warns when it is not.\n\n**Parameter values** are FHIR search values and may contain references that the\ngenerator resolves:\n\n| Reference | Resolves to |\n|---|---|\n| `{vs:<id>}` | canonical URL of the ValueSet with that id |\n| `{od:<id>.code}` | `system|code` token(s) of the ObservationDefinition's code |\n| `{od:<id>.unit}` | `system|code` of the ObservationDefinition's quantitative unit |\n| `{od:<id>.valid}` | canonical URL of the ObservationDefinition's valid coded value set |\n| `{vs:<canonical URL>}` | a ValueSet maintained elsewhere (for example ART-DECOR), referenced by canonical |\n\nA value may also be a literal: `code:in=<canonical URL>` names an external value set, and\n`type=system|code,system|code` lists codes inline. Literal codes on a `code` parameter of a\nrequirement criterion are added to the generated code value set.\n\nAnything else in curly braces, such as `{period.start}`, is a placeholder that\nthe exporter fills in at run time."
    },
    {
      "id" : "data-requirement-definition.id",
      "path" : "data-requirement-definition.id",
      "short" : "Data requirement identifier, e.g. 'k363-calprotectin-before-scopie'.",
      "definition" : "Data requirement identifier, e.g. 'k363-calprotectin-before-scopie'.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "data-requirement-definition.version",
      "path" : "data-requirement-definition.version",
      "short" : "Semantic version of this data requirement.",
      "definition" : "Semantic version of this data requirement.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "data-requirement-definition.title",
      "path" : "data-requirement-definition.title",
      "short" : "Human-readable name.",
      "definition" : "Human-readable name.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "data-requirement-definition.description",
      "path" : "data-requirement-definition.description",
      "short" : "What the data is needed for.",
      "definition" : "What the data is needed for.",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "markdown"
      }]
    },
    {
      "id" : "data-requirement-definition.requirement",
      "path" : "data-requirement-definition.requirement",
      "short" : "Id of another DataRequirementDefinition this one builds on. Its criteria and postFilters (and those of the requirements it builds on) are part of this one, so a KPI that needs the data of another KPI plus more lists that KPI here and adds only its own criteria. Cycles are not allowed.",
      "definition" : "Id of another DataRequirementDefinition this one builds on. Its criteria and postFilters (and those of the requirements it builds on) are part of this one, so a KPI that needs the data of another KPI plus more lists that KPI here and adds only its own criteria. Cycles are not allowed.",
      "min" : 0,
      "max" : "*",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "data-requirement-definition.criteria",
      "path" : "data-requirement-definition.criteria",
      "short" : "The data needed, in addition to that of the requirements it builds on. A data requirement has at least one criterion or builds on at least one other requirement.",
      "definition" : "The data needed, in addition to that of the requirements it builds on. A data requirement has at least one criterion or builds on at least one other requirement.",
      "min" : 0,
      "max" : "*",
      "type" : [{
        "code" : "BackboneElement"
      }]
    },
    {
      "id" : "data-requirement-definition.criteria.resource",
      "path" : "data-requirement-definition.criteria.resource",
      "short" : "FHIR resource type, e.g. Observation.",
      "definition" : "FHIR resource type, e.g. Observation.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "code"
      }]
    },
    {
      "id" : "data-requirement-definition.criteria.param",
      "path" : "data-requirement-definition.criteria.param",
      "short" : "A FHIR search parameter.",
      "definition" : "A FHIR search parameter.",
      "min" : 0,
      "max" : "*",
      "type" : [{
        "code" : "BackboneElement"
      }]
    },
    {
      "id" : "data-requirement-definition.criteria.param.name",
      "path" : "data-requirement-definition.criteria.param.name",
      "short" : "Search parameter name including modifier, e.g. 'code:in'.",
      "definition" : "Search parameter name including modifier, e.g. 'code:in'.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "data-requirement-definition.criteria.param.value",
      "path" : "data-requirement-definition.criteria.param.value",
      "short" : "Search value; may contain {vs:...} / {od:...} references and {placeholders}. Either value or coding.",
      "definition" : "Search value; may contain {vs:...} / {od:...} references and {placeholders}. Either value or coding.",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "data-requirement-definition.criteria.param.coding",
      "path" : "data-requirement-definition.criteria.param.coding",
      "short" : "Codes for a token parameter, one per line with their display, instead of a value. The generator joins them into the search value system|code,system|code and shows the displays on the dataset page and in the generated code value set.",
      "definition" : "Codes for a token parameter, one per line with their display, instead of a value. The generator joins them into the search value system|code,system|code and shows the displays on the dataset page and in the generated code value set.",
      "min" : 0,
      "max" : "*",
      "type" : [{
        "code" : "Coding"
      }]
    },
    {
      "id" : "data-requirement-definition.criteria.element",
      "path" : "data-requirement-definition.criteria.element",
      "short" : "Elements of the resource that must be released, as ElementName (e.g. 'value[x]'). Drives _elements and bounds the generated profile.",
      "definition" : "Elements of the resource that must be released, as ElementName (e.g. 'value[x]'). Drives _elements and bounds the generated profile.",
      "min" : 0,
      "max" : "*",
      "type" : [{
        "code" : "string"
      }]
    },
    {
      "id" : "data-requirement-definition.postFilter",
      "path" : "data-requirement-definition.postFilter",
      "short" : "Logic that cannot be expressed as a FHIR search and is applied after the query.",
      "definition" : "Logic that cannot be expressed as a FHIR search and is applied after the query.",
      "min" : 0,
      "max" : "*",
      "type" : [{
        "code" : "BackboneElement"
      }]
    },
    {
      "id" : "data-requirement-definition.postFilter.description",
      "path" : "data-requirement-definition.postFilter.description",
      "short" : "What is filtered or related, in words.",
      "definition" : "What is filtered or related, in words.",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "markdown"
      }]
    },
    {
      "id" : "data-requirement-definition.postFilter.expression",
      "path" : "data-requirement-definition.postFilter.expression",
      "short" : "Optional formalisation (FHIRPath or pseudo-code) evaluated by the exporter or the downstream calculation.",
      "definition" : "Optional formalisation (FHIRPath or pseudo-code) evaluated by the exporter or the downstream calculation.",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "string"
      }]
    }]
  }
}

```
