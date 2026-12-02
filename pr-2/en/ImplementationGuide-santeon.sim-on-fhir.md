# Resource SIM on FHIR



## Resource Content

```json
{
  "resourceType" : "ImplementationGuide",
  "id" : "santeon.sim-on-fhir",
  "language" : "en",
  "url" : "https://ig.santeon.nl/sim-on-fhir/ImplementationGuide/santeon.sim-on-fhir",
  "version" : "0.1.0-snapshot-0e66779",
  "name" : "SanteonSimOnFhir",
  "title" : "SIM on FHIR",
  "status" : "draft",
  "date" : "2026-12-02T11:15:07+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "How the Santeon Informatie Model (SIM) maps to FHIR: SIM logical models, FHIR profiles, datasets with their data requirements and profiles, and de-identification of exports.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "packageId" : "santeon.sim-on-fhir",
  "license" : "CC0-1.0",
  "fhirVersion" : ["4.0.1"],
  "dependsOn" : [{
    "id" : "nictiz_nl_gbb",
    "uri" : "http://ig.nictiz.nl/gbb/ImplementationGuide/nictiz.nl.gbb",
    "packageId" : "nictiz.nl.gbb",
    "version" : "1.0.0-alpha.2"
  },
  {
    "id" : "hl7_fhir_eu_base",
    "uri" : "http://hl7.eu/fhir/base/ImplementationGuide/hl7.fhir.eu.base",
    "packageId" : "hl7.fhir.eu.base",
    "version" : "2.0.1"
  },
  {
    "id" : "hl7_fhir_uv_tools_r4",
    "uri" : "http://hl7.org/fhir/tools/ImplementationGuide/hl7.fhir.uv.tools",
    "packageId" : "hl7.fhir.uv.tools.r4",
    "version" : "1.3.0"
  },
  {
    "id" : "hl7_terminology_r4",
    "uri" : "http://terminology.hl7.org/ImplementationGuide/hl7.terminology",
    "packageId" : "hl7.terminology.r4",
    "version" : "7.4.0"
  },
  {
    "id" : "hl7_fhir_uv_extensions_r4",
    "uri" : "http://hl7.org/fhir/extensions/ImplementationGuide/hl7.fhir.uv.extensions",
    "packageId" : "hl7.fhir.uv.extensions.r4",
    "version" : "5.3.0"
  }],
  "definition" : {
    "extension" : [{
      "extension" : [{
        "url" : "code",
        "valueCode" : "copyrightyear"
      },
      {
        "url" : "value",
        "valueString" : "2025+"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "releaselabel"
      },
      {
        "url" : "value",
        "valueString" : "ci-build"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "show-inherited-invariants"
      },
      {
        "url" : "value",
        "valueString" : "false"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "path-binary"
      },
      {
        "url" : "value",
        "valueString" : "input/static"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "tx"
      },
      {
        "url" : "value",
        "valueString" : "http://decor.nictiz.nl/fhir/4.0/san-gen-"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "generate-expansion"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "autoload-resources"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "path-liquid-template"
      },
      {
        "url" : "value",
        "valueString" : "template/liquid"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "path-liquid-template"
      },
      {
        "url" : "value",
        "valueString" : "input/liquid"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "path-image-source"
      },
      {
        "url" : "value",
        "valueString" : "input/images-source"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "path-image-source"
      },
      {
        "url" : "value",
        "valueString" : "template/images-source"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "path-qa"
      },
      {
        "url" : "value",
        "valueString" : "temp/qa"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "path-temp"
      },
      {
        "url" : "value",
        "valueString" : "temp/pages"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "path-output"
      },
      {
        "url" : "value",
        "valueString" : "output"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "path-suppressed-warnings"
      },
      {
        "url" : "value",
        "valueString" : "input/ignoreWarnings.txt"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "path-history"
      },
      {
        "url" : "value",
        "valueString" : "https://ig.santeon.nl/sim-on-fhir/history.html"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "template-html"
      },
      {
        "url" : "value",
        "valueString" : "template-page.html"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "template-md"
      },
      {
        "url" : "value",
        "valueString" : "template-page-md.html"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "apply-contact"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "apply-context"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "apply-copyright"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "apply-jurisdiction"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "apply-license"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "apply-publisher"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "apply-version"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "apply-wg"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "active-tables"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "fmm-definition"
      },
      {
        "url" : "value",
        "valueString" : "http://hl7.org/fhir/versions.html#maturity"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "propagate-status"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "excludelogbinaryformat"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "tabbed-snapshots"
      },
      {
        "url" : "value",
        "valueString" : "true"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    },
    {
      "extension" : [{
        "url" : "code",
        "valueCode" : "i18n-default-lang"
      },
      {
        "url" : "value",
        "valueString" : "en"
      }],
      "url" : "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
    }],
    "resource" : [{
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/implementationguide-resource-format",
        "valueCode" : "application/fhir+json"
      },
      {
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Binary"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Binary-cva-acute-procedures.html"
      }],
      "reference" : {
        "reference" : "Binary/cva-acute-procedures"
      },
      "name" : "Acute CVA-verrichtingen",
      "description" : "Stroke procedures coded in SNOMED CT: imaging, thrombolysis, thrombectomy, bladder catheter.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ObservationDefinition"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ObservationDefinition-od-alcohol-use.html"
      }],
      "reference" : {
        "reference" : "ObservationDefinition/od-alcohol-use"
      },
      "name" : "Alcoholgebruik",
      "description" : "Alcohol use status; the answer is a code from the valid coded value set.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/implementationguide-resource-format",
        "valueCode" : "application/fhir+json"
      },
      {
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Binary"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Binary-alcohol-status-recorded.html"
      }],
      "reference" : {
        "reference" : "Binary/alcohol-status-recorded"
      },
      "name" : "Alcoholgebruik vastgelegd",
      "description" : "Alcohol use status recorded, with a coded answer.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ValueSet"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ValueSet-2.16.840.1.113883.2.4.3.11.60.40.2.7.3.2--20200901000000.html"
      }],
      "reference" : {
        "reference" : "ValueSet/2.16.840.1.113883.2.4.3.11.60.40.2.7.3.2--20200901000000"
      },
      "name" : "AlcoholGebruikStatusCodelijst",
      "description" : "AlcoholGebruikStatusCodelijst",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-SIMAlgemeneMeting.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/SIMAlgemeneMeting"
      },
      "name" : "Algemene meting (model)",
      "description" : "Generiek logisch model voor een algemene meting binnen het Santeon Informatiemodel.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ObservationDefinition"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ObservationDefinition-od-calprotectin.html"
      }],
      "reference" : {
        "reference" : "ObservationDefinition/od-calprotectin"
      },
      "name" : "Calprotectine (feces)",
      "description" : "Faecal calprotectin, numeric result in microgram per gram.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-carePlan-san.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/carePlan-san"
      },
      "name" : "CarePlan (SAN)",
      "description" : "Santeon FHIR R4-profiel voor zorgplannen (deelname aan een zorgpad of thuismonitoringprogramma), gebaseerd op het Santeon Informatiemodel (SIMCarePlan) en afgeleid van FHIR R4 CarePlan.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ValueSet"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ValueSet-2.16.840.1.113883.2.4.3.11.60.124.11.140--20240925070229.html"
      }],
      "reference" : {
        "reference" : "ValueSet/2.16.840.1.113883.2.4.3.11.60.124.11.140--20240925070229"
      },
      "name" : "CareplanCategoryCodelijst",
      "description" : "CareplanCategoryCodelijst",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-condition-san.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/condition-san"
      },
      "name" : "Condition (SAN)",
      "description" : "Santeon FHIR R4-profiel voor aandoeningen en diagnoses, afgeleid van Nictiz nl-core-Condition. SIMDBC is de beoogde bron voor de diagnosegegevens. De mapping vanuit het Santeon Informatiemodel is nog niet vastgelegd.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-SIMContact.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/SIMContact"
      },
      "name" : "Contact (model)",
      "description" : "Generiek logisch model voor een zorgcontact binnen het Santeon Informatiemodel.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/implementationguide-resource-format",
        "valueCode" : "application/fhir+json"
      },
      {
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Binary"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Binary-sb-cva-group.html"
      }],
      "reference" : {
        "reference" : "Binary/sb-cva-group"
      },
      "name" : "CVA bij volwassenen (Group sb-cva)",
      "description" : "Patients in the sb-cva Group: adults with a stroke diagnosis since 2018.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-data-requirement-definition.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/data-requirement-definition"
      },
      "name" : "Data requirement (model)",
      "description" : "The data a use (a KPI, a questionnaire, an analysis) needs, expressed as a list of\nFHIR search criteria and the elements to release. The data requirements of a dataset\ndetermine its profiles: the generated profiles accept exactly the codes and elements\nthey ask for, and the generated export request selects exactly the records they\nfilter on. Every element asked for must be allowed by the hand-written SAN profile\nthe generated profile derives from; the generator warns when it is not.\n\n**Parameter values** are FHIR search values and may contain references that the\ngenerator resolves:\n\n| Reference | Resolves to |\n|---|---|\n| `{vs:<id>}` | canonical URL of the ValueSet with that id |\n| `{od:<id>.code}` | `system|code` token(s) of the ObservationDefinition's code |\n| `{od:<id>.unit}` | `system|code` of the ObservationDefinition's quantitative unit |\n| `{od:<id>.valid}` | canonical URL of the ObservationDefinition's valid coded value set |\n| `{vs:<canonical URL>}` | a ValueSet maintained elsewhere (for example ART-DECOR), referenced by canonical |\n\nA value may also be a literal: `code:in=<canonical URL>` names an external value set, and\n`type=system|code,system|code` lists codes inline. Literal codes on a `code` parameter of a\nrequirement criterion are added to the generated code value set.\n\nAnything else in curly braces, such as `{period.start}`, is a placeholder that\nthe exporter fills in at run time.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-dataset-definition.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/dataset-definition"
      },
      "name" : "Dataset definition (model)",
      "description" : "One dataset (for example sb-ibd or sb-copd): the data requirement that selects the\npatients of the Group, and the data requirements whose data the export releases. The\ngenerator resolves a dataset into a `Group` (the criteria of the group requirement as\nbulk-data `member-filter`s), a `Parameters`\n(`_type`, `_typeFilter`, `_elements`) and one profile per resource type (derived from\nthe SAN profile), and renders the whole definition as a readable page.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "CodeSystem"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "CodeSystem-nza-dbc-diagnose-0313.html"
      }],
      "reference" : {
        "reference" : "CodeSystem/nza-dbc-diagnose-0313"
      },
      "name" : "DBC-diagnosen specialisme 0313 (NZa), fragment",
      "description" : "DBC-diagnosen specialisme 0313 uit het NZa dbc-pakket, bestand '20260101 Elektronische Typeringslijst v20250501.csv' (PUC_789350_22). Omgezet door _syncDefinitions.py. De OID is een aanname. Alleen de codes die de definities gebruiken.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "CodeSystem"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "CodeSystem-nza-dbc-diagnose-0318.html"
      }],
      "reference" : {
        "reference" : "CodeSystem/nza-dbc-diagnose-0318"
      },
      "name" : "DBC-diagnosen specialisme 0318 (NZa), fragment",
      "description" : "DBC-diagnosen specialisme 0318 uit het NZa dbc-pakket, bestand '20260101 Elektronische Typeringslijst v20250501.csv' (PUC_789350_22). Omgezet door _syncDefinitions.py. De OID is een aanname. Alleen de codes die de definities gebruiken.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-SIMDBC.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/SIMDBC"
      },
      "name" : "DBC/Zorgtraject (model)",
      "description" : "Generiek logisch model voor een DBC binnen het Santeon Informatiemodel.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "CodeSystem"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "CodeSystem-deidentification-action-cs.html"
      }],
      "reference" : {
        "reference" : "CodeSystem/deidentification-action-cs"
      },
      "name" : "De-identification Action Code System",
      "description" : "The transformations a de-identification rule may apply to an element.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ValueSet"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ValueSet-deidentification-action-vs.html"
      }],
      "reference" : {
        "reference" : "ValueSet/deidentification-action-vs"
      },
      "name" : "De-identification Action Value Set",
      "description" : "Allowed values for a de-identification rule's action.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-deidentification-ruleset.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/deidentification-ruleset"
      },
      "name" : "De-identification ruleset (model)",
      "description" : "A fully-resolved (effective) set of de-identification rules for one export.\nIt carries the actual rules in force, with no reference to a base ruleset\nplus differences. Together with the export Parameters (which declare the\nreleased elements via _elements), it fully describes how an export is\nde-identified.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-encounter-san.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/encounter-san"
      },
      "name" : "Encounter (SAN)",
      "description" : "Santeon FHIR R4-profiel voor zorgcontacten, gebaseerd op het Santeon Informatiemodel (SIMContact) en afgeleid van FHIR R4 Encounter.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-episodeOfCare-san.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/episodeOfCare-san"
      },
      "name" : "EpisodeOfCare (SAN)",
      "description" : "Santeon FHIR R4-profiel voor zorgepisodes, gebaseerd op het Santeon Informatiemodel (SIMDBC) en afgeleid van FHIR R4 EpisodeOfCare.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-SIMFasering.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/SIMFasering"
      },
      "name" : "Fasering (model)",
      "description" : "Generiek logisch model voor een procesfasering binnen het Santeon Informatiemodel, bijvoorbeeld faseringen rondom een operatie.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/implementationguide-resource-format",
        "valueCode" : "application/fhir+json"
      },
      {
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Binary"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Binary-sb-ibd-group.html"
      }],
      "reference" : {
        "reference" : "Binary/sb-ibd-group"
      },
      "name" : "IBD bij volwassenen (Group sb-ibd)",
      "description" : "Patients in the sb-ibd Group: adults with an IBD DBC since 2018.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/implementationguide-resource-format",
        "valueCode" : "application/fhir+json"
      },
      {
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Binary"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Binary-k312-scopie.html"
      }],
      "reference" : {
        "reference" : "Binary/k312-scopie"
      },
      "name" : "K3.1.2 Scopie",
      "description" : "Number of adult IBD patients with a scopie since 2018.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/implementationguide-resource-format",
        "valueCode" : "application/fhir+json"
      },
      {
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Binary"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Binary-k363-calprotectin-before-scopie.html"
      }],
      "reference" : {
        "reference" : "Binary/k363-calprotectin-before-scopie"
      },
      "name" : "K3.6.3 Calprotectine voor scopie",
      "description" : "Share of adult IBD patients with a scopie that was preceded by a faecal calprotectin measurement within 90 days.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/implementationguide-resource-format",
        "valueCode" : "application/fhir+json"
      },
      {
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Binary"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Binary-luscii-prems.html"
      }],
      "reference" : {
        "reference" : "Binary/luscii-prems"
      },
      "name" : "Luscii PREMs",
      "description" : "Completed Luscii PREM questionnaires (remote care experience).",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Questionnaire"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Questionnaire-2.16.840.1.113883.2.4.3.11.60.124.27.62--20250714064425.html"
      },
      {
        "extension" : [{
          "url" : "type",
          "valueCode" : "ValueSet"
        },
        {
          "url" : "id",
          "valueId" : "vs-2bcaf202-4482-423a-8af2-024482423a77"
        },
        {
          "url" : "title",
          "valueString" : "ValueSet"
        },
        {
          "url" : "description",
          "valueString" : "Luscii\\_PREMs\\_AL\\_01"
        }],
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/contained-resource-information"
      },
      {
        "extension" : [{
          "url" : "type",
          "valueCode" : "ValueSet"
        },
        {
          "url" : "id",
          "valueId" : "vs-b40c81d2-7947-48c2-8c81-d2794748c21f"
        },
        {
          "url" : "title",
          "valueString" : "ValueSet"
        },
        {
          "url" : "description",
          "valueString" : "Luscii\\_PREMs\\_AL\\_02"
        }],
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/contained-resource-information"
      },
      {
        "extension" : [{
          "url" : "type",
          "valueCode" : "ValueSet"
        },
        {
          "url" : "id",
          "valueId" : "vs-4a411563-2520-4343-8115-6325207343ce"
        },
        {
          "url" : "title",
          "valueString" : "ValueSet"
        },
        {
          "url" : "description",
          "valueString" : "Luscii\\_PREMs\\_AL\\_03"
        }],
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/contained-resource-information"
      }],
      "reference" : {
        "reference" : "Questionnaire/2.16.840.1.113883.2.4.3.11.60.124.27.62--20250714064425"
      },
      "name" : "Luscii_PREMs",
      "description" : "Luscii\\_PREMs",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-SIMMedicatieAfspraak.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/SIMMedicatieAfspraak"
      },
      "name" : "Medicatieafspraak (model)",
      "description" : "Generiek logisch model voor een medicatieafspraak binnen het Santeon Informatiemodel.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-medicationRequest-san.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/medicationRequest-san"
      },
      "name" : "MedicationRequest (SAN)",
      "description" : "Santeon FHIR R4-profiel voor medicatieafspraken, gebaseerd op het Santeon Informatiemodel (SIMMedicatieAfspraak) en afgeleid van FHIR R4 MedicationRequest.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/implementationguide-resource-format",
        "valueCode" : "application/fhir+json"
      },
      {
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Binary"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Binary-cva-nihss.html"
      }],
      "reference" : {
        "reference" : "Binary/cva-nihss"
      },
      "name" : "NIHSS bij CVA",
      "description" : "NIH Stroke Scale total score, for the severity of a stroke.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ObservationDefinition"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ObservationDefinition-od-nihss-total.html"
      }],
      "reference" : {
        "reference" : "ObservationDefinition/od-nihss-total"
      },
      "name" : "NIHSS totaalscore",
      "description" : "Total score of the NIH Stroke Scale (0-42), a score without unit.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-observation-san.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/observation-san"
      },
      "name" : "Observation (SAN)",
      "description" : "Santeon FHIR R4-profiel voor algemene metingen, gebaseerd op het Santeon Informatiemodel (SIMAlgemeneMeting) en afgeleid van FHIR R4 Observation.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-sb-cva-observation.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/sb-cva-observation"
      },
      "name" : "Observation (sb-cva)",
      "description" : "Observation as exported in dataset sb-cva: derived from ObservationSan, generated from the data requirements of the dataset. Allowed codes: SbCvaObservationCode. Elements the dataset does not ask for are closed.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-sb-ibd-observation.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/sb-ibd-observation"
      },
      "name" : "Observation (sb-ibd)",
      "description" : "Observation as exported in dataset sb-ibd: derived from ObservationSan, generated from the data requirements of the dataset. Allowed codes: SbIbdObservationCode. Elements the dataset does not ask for are closed.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ValueSet"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ValueSet-sb-cva-observation-code.html"
      }],
      "reference" : {
        "reference" : "ValueSet/sb-cva-observation-code"
      },
      "name" : "Observation code (sb-cva)",
      "description" : "Every code the data requirements of dataset sb-cva ask for on Observation: the ObservationDefinition codes and the value sets referenced by its Observation criteria.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ValueSet"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ValueSet-sb-ibd-observation-code.html"
      }],
      "reference" : {
        "reference" : "ValueSet/sb-ibd-observation-code"
      },
      "name" : "Observation code (sb-ibd)",
      "description" : "Every code the data requirements of dataset sb-ibd ask for on Observation: the ObservationDefinition codes and the value sets referenced by its Observation criteria.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ValueSet"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ValueSet-observation-codes-san.html"
      }],
      "reference" : {
        "reference" : "ValueSet/observation-codes-san"
      },
      "name" : "Observation codes (SAN)",
      "description" : "Alle codes van de ObservationDefinitions (input/fsh/definitions/ObservationDefinitions.fsh): de toegestane Observation.code-waarden van ObservationSan.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:extension"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-od-component.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/od-component"
      },
      "name" : "ObservationDefinition Component",
      "description" : "Points from a panel ObservationDefinition (e.g. blood pressure) to the ObservationDefinition of one of its components (e.g. systolic). The component's own code and unit become a constraint on Observation.component in the generated profile.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-patient-san.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/patient-san"
      },
      "name" : "Patient (SAN)",
      "description" : "Santeon FHIR R4-profiel voor patiëntgegevens, gebaseerd op het Santeon Informatiemodel (SIMPatient) en afgeleid van Nictiz nl-core-Patient.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-sb-cva-patient.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/sb-cva-patient"
      },
      "name" : "Patient (sb-cva)",
      "description" : "Patient as exported in dataset sb-cva: derived from PatientSan, generated from the data requirements of the dataset. Elements the dataset does not ask for are closed.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-SIMPatient.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/SIMPatient"
      },
      "name" : "Patiënt (model)",
      "description" : "Generiek logisch model voor patiëntgegevens binnen het Santeon Informatiemodel.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-procedure-san.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/procedure-san"
      },
      "name" : "Procedure (SAN)",
      "description" : "Santeon FHIR R4-profiel voor verrichtingen, gebaseerd op het Santeon Informatiemodel (SIMVerrichting) en afgeleid van Nictiz nl-core-Procedure.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-sb-cva-procedure.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/sb-cva-procedure"
      },
      "name" : "Procedure (sb-cva)",
      "description" : "Procedure as exported in dataset sb-cva: derived from ProcedureSan, generated from the data requirements of the dataset. Allowed codes: SbCvaProcedureCode. Elements the dataset does not ask for are closed.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-sb-ibd-procedure.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/sb-ibd-procedure"
      },
      "name" : "Procedure (sb-ibd)",
      "description" : "Procedure as exported in dataset sb-ibd: derived from ProcedureSan, generated from the data requirements of the dataset. Allowed codes: SbIbdProcedureCode. Elements the dataset does not ask for are closed.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ValueSet"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ValueSet-sb-cva-procedure-code.html"
      }],
      "reference" : {
        "reference" : "ValueSet/sb-cva-procedure-code"
      },
      "name" : "Procedure code (sb-cva)",
      "description" : "Every code the data requirements of dataset sb-cva ask for on Procedure: the ObservationDefinition codes and the value sets referenced by its Procedure criteria.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ValueSet"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ValueSet-sb-ibd-procedure-code.html"
      }],
      "reference" : {
        "reference" : "ValueSet/sb-ibd-procedure-code"
      },
      "name" : "Procedure code (sb-ibd)",
      "description" : "Every code the data requirements of dataset sb-ibd ask for on Procedure: the ObservationDefinition codes and the value sets referenced by its Procedure criteria.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-questionnaireResponse-san.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/questionnaireResponse-san"
      },
      "name" : "QuestionnaireResponse (SAN)",
      "description" : "Santeon FHIR R4-profiel voor ingevulde vragenlijsten, gebaseerd op het Santeon Informatiemodel (SIMVragenlijstAntwoord) en afgeleid van FHIR R4 QuestionnaireResponse.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-sb-cva-questionnaireresponse.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/sb-cva-questionnaireresponse"
      },
      "name" : "QuestionnaireResponse (sb-cva)",
      "description" : "QuestionnaireResponse as exported in dataset sb-cva: derived from QuestionnaireResponseSan, generated from the data requirements of the dataset. Elements the dataset does not ask for are closed.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:resource"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-sb-ibd-questionnaireresponse.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/sb-ibd-questionnaireresponse"
      },
      "name" : "QuestionnaireResponse (sb-ibd)",
      "description" : "QuestionnaireResponse as exported in dataset sb-ibd: derived from QuestionnaireResponseSan, generated from the data requirements of the dataset. Elements the dataset does not ask for are closed.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ObservationDefinition"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ObservationDefinition-od-smoking-status.html"
      }],
      "reference" : {
        "reference" : "ObservationDefinition/od-smoking-status"
      },
      "name" : "Rookstatus",
      "description" : "Tobacco smoking status (illustrative); the answers come from the Nationale Terminologieserver. No KPI uses this measurement yet, so it is not part of the generated model.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/implementationguide-resource-format",
        "valueCode" : "application/fhir+json"
      },
      {
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Binary"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Binary-santeon-default.html"
      }],
      "reference" : {
        "reference" : "Binary/santeon-default"
      },
      "name" : "Santeon Standard De-identification Ruleset",
      "description" : "The default ruleset every Santeon export inherits unless overridden.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/implementationguide-resource-format",
        "valueCode" : "application/fhir+json"
      },
      {
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Binary"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Binary-sb-cva.html"
      }],
      "reference" : {
        "reference" : "Binary/sb-cva"
      },
      "name" : "sb-cva",
      "description" : "Dataset for adult stroke (CVA) patients.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Parameters"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Parameters-sb-cva-export.html"
      }],
      "reference" : {
        "reference" : "Parameters/sb-cva-export"
      },
      "name" : "sb-cva export parameters (generated)",
      "description" : "_type, _typeFilter and _elements of the sb-cva export.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Group"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Group-sb-cva-cohort.html"
      }],
      "reference" : {
        "reference" : "Group/sb-cva-cohort"
      },
      "name" : "sb-cva Group (generated)",
      "description" : "Group of the sb-cva dataset as bulk-data member-filters.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/implementationguide-resource-format",
        "valueCode" : "application/fhir+json"
      },
      {
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Binary"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Binary-sb-ibd.html"
      }],
      "reference" : {
        "reference" : "Binary/sb-ibd"
      },
      "name" : "sb-ibd",
      "description" : "Dataset for adult IBD patients.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Parameters"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Parameters-sb-ibd-export.html"
      }],
      "reference" : {
        "reference" : "Parameters/sb-ibd-export"
      },
      "name" : "sb-ibd export parameters (generated)",
      "description" : "_type, _typeFilter and _elements of the sb-ibd export.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "Group"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "Group-sb-ibd-cohort.html"
      }],
      "reference" : {
        "reference" : "Group/sb-ibd-cohort"
      },
      "name" : "sb-ibd Group (generated)",
      "description" : "Group of the sb-ibd dataset as bulk-data member-filters.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "ValueSet"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "ValueSet-TabakGebruikStatusCodelijst.html"
      }],
      "reference" : {
        "reference" : "ValueSet/TabakGebruikStatusCodelijst"
      },
      "name" : "TabakGebruikStatusCodelijst",
      "description" : "Codelijst voor de rookstatus van een patiënt, zoals gebruikt in het Santeon Informatiemodel (SIM-versie 2024-04-24).",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-SIMVerrichting.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/SIMVerrichting"
      },
      "name" : "Verrichting (model)",
      "description" : "Generiek logisch model voor een verrichting binnen het Santeon Informatiemodel.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-SIMVragenlijstAntwoord.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/SIMVragenlijstAntwoord"
      },
      "name" : "Vragenlijstantwoord (model)",
      "description" : "Generiek logisch model voor een antwoord op een vraag uit een ingevulde vragenlijst binnen het Santeon Informatiemodel.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "CodeSystem"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "CodeSystem-nza-zorgactiviteit.html"
      }],
      "reference" : {
        "reference" : "CodeSystem/nza-zorgactiviteit"
      },
      "name" : "Zorgactiviteiten (NZa), fragment",
      "description" : "Zorgactiviteiten uit het NZa dbc-pakket, bestand '20260101 Zorgactiviteiten Tabel v20251001.csv' (PUC_801981_22). Omgezet door _syncDefinitions.py. De OID is een aanname. Alleen de codes die de definities gebruiken.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "StructureDefinition:logical"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "StructureDefinition-SIMCarePlan.html"
      }],
      "reference" : {
        "reference" : "StructureDefinition/SIMCarePlan"
      },
      "name" : "Zorgplan (model)",
      "description" : "Generiek logisch model voor een zorgplan (deelname aan een zorgpad of thuismonitoringprogramma) binnen het Santeon Informatiemodel.",
      "exampleBoolean" : false
    },
    {
      "extension" : [{
        "url" : "http://hl7.org/fhir/tools/StructureDefinition/resource-information",
        "valueString" : "CodeSystem"
      },
      {
        "url" : "http://hl7.org/fhir/StructureDefinition/implementationguide-page",
        "valueUri" : "CodeSystem-nza-zorgtype.html"
      }],
      "reference" : {
        "reference" : "CodeSystem/nza-zorgtype"
      },
      "name" : "Zorgtypen (NZa), fragment",
      "description" : "Zorgtypen uit het NZa dbc-pakket, bestand '20260101 Elektronische Typeringslijst v20250501.csv' (PUC_789350_22). Omgezet door _syncDefinitions.py. De OID is een aanname. Alleen de codes die de definities gebruiken.",
      "exampleBoolean" : false
    }],
    "page" : {
      "nameUrl" : "toc.html",
      "title" : "Table of Contents",
      "generation" : "html",
      "page" : [{
        "nameUrl" : "index.html",
        "title" : "Home",
        "generation" : "markdown"
      },
      {
        "nameUrl" : "CLMs.html",
        "title" : "SIM Logical Models",
        "generation" : "markdown"
      },
      {
        "nameUrl" : "profiles.html",
        "title" : "FHIR Profiles",
        "generation" : "markdown"
      },
      {
        "nameUrl" : "datasets.html",
        "title" : "Datasets",
        "generation" : "markdown",
        "page" : [{
          "nameUrl" : "sb-ibd.html",
          "title" : "sb-ibd",
          "generation" : "markdown"
        },
        {
          "nameUrl" : "sb-cva.html",
          "title" : "sb-cva",
          "generation" : "markdown"
        }]
      },
      {
        "nameUrl" : "data-requirements.html",
        "title" : "Data requirements",
        "generation" : "markdown"
      },
      {
        "nameUrl" : "deidentification.html",
        "title" : "De-identification",
        "generation" : "markdown"
      }]
    },
    "parameter" : [{
      "code" : "path-resource",
      "value" : "input/capabilities"
    },
    {
      "code" : "path-resource",
      "value" : "input/examples"
    },
    {
      "code" : "path-resource",
      "value" : "input/extensions"
    },
    {
      "code" : "path-resource",
      "value" : "input/models"
    },
    {
      "code" : "path-resource",
      "value" : "input/operations"
    },
    {
      "code" : "path-resource",
      "value" : "input/profiles"
    },
    {
      "code" : "path-resource",
      "value" : "input/resources"
    },
    {
      "code" : "path-resource",
      "value" : "input/vocabulary"
    },
    {
      "code" : "path-resource",
      "value" : "input/maps"
    },
    {
      "code" : "path-resource",
      "value" : "input/testing"
    },
    {
      "code" : "path-resource",
      "value" : "input/history"
    },
    {
      "code" : "path-resource",
      "value" : "fsh-generated/resources"
    },
    {
      "code" : "path-pages",
      "value" : "template/config"
    },
    {
      "code" : "path-pages",
      "value" : "input/assets"
    },
    {
      "code" : "path-pages",
      "value" : "input/images"
    },
    {
      "code" : "path-tx-cache",
      "value" : "input-cache/txcache"
    }]
  }
}

```
