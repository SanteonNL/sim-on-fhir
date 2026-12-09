// Locally composed value set: the answers of od-feces-consistency (sb-ibd).
// The codes are SNOMED CT; the generator checks each of them against the NTS ($lookup),
// so a typo or an inactive code stops the run. Illustrative example.

ValueSet: FecesConsistentieSan
Id: feces-consistentie-san
Title: "Consistentie van feces (SAN)"
Description: "Toegestane antwoorden voor de consistentie van de ontlasting: een lokale selectie uit SNOMED CT."
* ^status = #draft
* ^experimental = true
* $SCT#75295004 "harde feces"
* $SCT#27731006 "zachte feces"
* $SCT#398032003 "losse feces"
* $SCT#398212009 "vloeibare feces"
* $SCT#167614006 "consistentie van feces normaal"
