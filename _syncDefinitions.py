#!/usr/bin/env python3
"""
_syncDefinitions.py

Finds the terminology and Questionnaires the definitions use but do not define, pins
their version and keeps a local copy. Nothing needs registering: a canonical is enough.

Resolution, per canonical (ValueSet, CodeSystem, Questionnaire), in this order:
  1. local      defined in the FSH of this repository, or in a FHIR package of
                sushi-config.yaml (the generator finds these itself; never locked)
  2. ART-DECOR  a canonical on decor.nictiz.nl is itself the download address,
                whatever the project: <canonical> gives the latest version,
                <canonical>--<effectiveDate> a fixed one
  3. NTS        the Nationale Terminologieserver: a ValueSet is searched by url,
                a CodeSystem is checked per code with CodeSystem/$lookup and
                membership of a ValueSet that cannot be expanded here with
                ValueSet/$validate-code. Signs in the way HipsETL does (OpenID
                password grant, client cli_client) with NTS_USERNAME and
                NTS_PASSWORD (.env or environment), never stored in this repository.
  4. fallback   a few code systems the NTS does not serve (FALLBACK below: UCUM on
                tx.fhir.org)
The NZa code tables are on no FHIR server; they are listed in
input/fsh/definitions/nza-tables.yaml and converted into FHIR CodeSystems.

The pinned version of every resolved canonical is kept in terminology-lock.json
(committed, like a package-lock): the first run that meets a canonical pins the version
the source has then; after that it stays until `update`. The downloaded copies live in
input/resources/ (what the IG renders) and terminology-cache/ (validation input); both
are rebuilt from the lock by `fetch` and not committed.

  py -3 _syncDefinitions.py fetch     download every locked definition marked "download"
                                    into input/resources/ and every NZa table into
                                    terminology-cache/; --force downloads again
  py -3 _syncDefinitions.py check     ask the source for the latest version of every
                                    locked definition; exit 1 when one has moved on
  py -3 _syncDefinitions.py update [canonical ...]
                                    move locked definitions to the latest version and
                                    download them; then regenerate
  py -3 _syncDefinitions.py show <nza key | canonical> [text]
                                    list the codes of an NZa table or of a locked
                                    CodeSystem as the generator validates against
                                    them; `text` filters on code, display or system

Lock entry (terminology-lock.json, keyed by the canonical without version):
  type       ValueSet | Questionnaire | CodeSystem
  source     decor | nts | fhir
  base       the server base the definition comes from
  canonical  the pinned canonical as profiles and queries use it (ART-DECOR:
             with --<effectiveDate>)
  version    the pinned version ("" for an implicit value set or a $lookup code system)
  mode       download   enumerable content: downloaded, so the IG renders it and
                        codes are checked without a server
             reference  cannot be downloaded (a SNOMED ECL query, a value set with
                        filters): membership is asked with ValueSet/$validate-code
             lookup     a CodeSystem checked per code with CodeSystem/$lookup; the
                        answers are kept in terminology-cache/ as a fragment
  key        file name stem of the copies (derived from the canonical)

NZa tables (nza-tables.yaml), one block per table:
  table      typeringslijst-diagnose | typeringslijst-zorgtype | zorgactiviteiten
  puc        the document identifier on puc.overheid.nl, e.g. PUC_789350_22
  canonical  the code system URL; for DBC-diagnoses it contains {specialisme}, which
             becomes the specialism code without leading zeros (one code system per
             specialism)
  version    the file version, e.g. 20250501, as in "... v20250501.zip"
fetch converts a table into complete FHIR CodeSystems, with the validity of every code,
kept as a Bundle in terminology-cache/. The NZa has no version API: compare by hand with
the current dbc-pakket and change puc and version.

Standard library only.
"""

import argparse
import csv
import io
import json
import os
import re
import sys
import zipfile
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path

ROOT = Path(__file__).resolve().parent
NZA_FILE = ROOT / "input" / "fsh" / "definitions" / "nza-tables.yaml"
LOCK_FILE = ROOT / "terminology-lock.json"
OUT_DIR = ROOT / "input" / "resources"
DECOR_HOSTS = ("decor.nictiz.nl",)
DECOR_BASE = "https://decor.nictiz.nl/fhir/4.0/public"  # serves every project's definitions by id, whatever the project
NTS_BASE = "https://terminologieserver.nl/fhir"
# Code systems the NTS does not serve, with the server that checks them per code ($lookup)
FALLBACK = {"http://unitsofmeasure.org": "https://tx.fhir.org/r4"}
TYPES = ("ValueSet", "Questionnaire", "CodeSystem")
PUC_BASE = "https://puc.overheid.nl/PUC/Handlers/DownloadDocument.ashx"
NZA_TABLES = ("typeringslijst-diagnose", "typeringslijst-zorgtype", "zorgactiviteiten")
TYPERING_AS = {"typeringslijst-zorgtype": "1", "typeringslijst-diagnose": "3"}  # As code in the typeringslijst
CACHE_DIR = ROOT / "terminology-cache"
NTS_TOKEN_URL = "https://terminologieserver.nl/authorisation/auth/realms/nictiz/protocol/openid-connect/token"
TIMEOUT = 30


class SyncError(Exception):
    pass


def load_dotenv(path=ROOT / ".env"):
    """KEY=value lines from .env (not committed) as environment variables, e.g. NTS_USERNAME and
    NTS_PASSWORD; a variable that is already set wins."""
    try:
        lines = path.read_text(encoding="utf-8").splitlines()
    except OSError:
        return
    for line in lines:
        line = line.strip()
        if not line or line.startswith("#") or "=" not in line:
            continue
        k, _, v = line.removeprefix("export ").partition("=")
        v = v.strip()
        if len(v) >= 2 and v[0] == v[-1] and v[0] in "'\"":
            v = v[1:-1]
        os.environ.setdefault(k.strip(), v)


load_dotenv()


# ---------------------------------------------------------------------------
# nza-tables.yaml: a small YAML subset, one top-level key per table with flat
# `field: value` lines (optionally quoted) and # comments.
BLOCK = re.compile(r"^([A-Za-z0-9._-]+):\s*(#.*)?$")
FIELD = re.compile(r"^  ([A-Za-z0-9_]+):\s*(.*?)\s*$")


def _value(raw):
    if raw[:1] in ("'", '"') and raw[-1:] == raw[:1] and len(raw) >= 2:
        return raw[1:-1]
    return re.sub(r"\s+#.*$", "", raw)


def parse_nza(text):
    out, cur = [], None
    for line in text.splitlines():
        if not line.strip() or line.lstrip().startswith("#"):
            continue
        m = BLOCK.match(line)
        if m:
            cur = {"key": m.group(1)}
            out.append(cur)
            continue
        m = FIELD.match(line)
        if m and cur is not None:
            cur[m.group(1)] = _value(m.group(2))
            continue
        raise SyncError(f"{NZA_FILE.name}: cannot read line {line!r}")
    for e in out:
        e.update(type="CodeSystem", source="nza", mode="table", base=PUC_BASE)
        e.setdefault("display", "error")
        if e.get("table") not in NZA_TABLES or not e.get("puc"):
            raise SyncError(f"{NZA_FILE.name}: '{e['key']}' needs a puc and a table ({' | '.join(NZA_TABLES)})")
        if not e.get("canonical") or not e.get("version"):
            raise SyncError(f"{NZA_FILE.name}: '{e['key']}' needs a canonical and a version")
    return out


def load_nza():
    return parse_nza(NZA_FILE.read_text(encoding="utf-8")) if NZA_FILE.exists() else []


# ---------------------------------------------------------------------------
# The lock: terminology-lock.json
# ---------------------------------------------------------------------------
def unversioned(canonical):
    """The canonical without |version and without an ART-DECOR --effectiveDate: the lock key."""
    return canonical.split("|")[0].split("--")[0]


def is_decor(url):
    return urllib.parse.urlparse(url).hostname in DECOR_HOSTS


def key_of(canonical):
    """A file name stem for the copies of a definition: ART-DECOR its OID, else the URL as a slug."""
    if is_decor(canonical):
        return split_decor(canonical)[0]
    u = re.sub(r"^[a-z]+:/*", "", unversioned(canonical))
    return re.sub(r"[^A-Za-z0-9._]+", "-", u).strip("-")[:80]


def load_lock():
    try:
        data = json.loads(LOCK_FILE.read_text(encoding="utf-8"))
    except FileNotFoundError:
        return {}
    except ValueError as e:
        raise SyncError(f"{LOCK_FILE.name} is not valid JSON: {e}")
    return {k: dict(v, key=v.get("key") or key_of(k)) for k, v in data.get("definitions", {}).items()}


LOCK_FIELDS = ("type", "source", "base", "canonical", "version", "mode", "key")


def save_lock(lock):
    data = {"_comment": "GENERATED by _syncDefinitions.py / _generateFromDefinitions.py: the pinned version of "
                        "every external definition the definitions use. Commit it. "
                        "Change a pin with: py -3 _syncDefinitions.py update [canonical]",
            "definitions": {k: {f: lock[k][f] for f in LOCK_FIELDS if f in lock[k]} for k in sorted(lock)}}
    text = json.dumps(data, indent=2, ensure_ascii=False) + "\n"
    if not LOCK_FILE.exists() or LOCK_FILE.read_text(encoding="utf-8") != text:
        LOCK_FILE.write_text(text, encoding="utf-8", newline="\n")
        return True
    return False


_NTS_TOKEN = {}


def nts_token():
    """Bearer token for the Nationale Terminologieserver (OpenID password grant, as HipsETL does)."""
    if "t" in _NTS_TOKEN:
        return _NTS_TOKEN["t"]
    if "error" in _NTS_TOKEN:  # sign in once per run: repeated failures can lock the account
        raise SyncError(_NTS_TOKEN["error"])
    try:
        return _nts_sign_in()
    except SyncError as e:
        _NTS_TOKEN["error"] = str(e)
        raise


def _nts_sign_in():
    user, pwd = os.environ.get("NTS_USERNAME"), os.environ.get("NTS_PASSWORD")
    if not user or not pwd:
        raise SyncError("NTS_USERNAME and NTS_PASSWORD are not set (an account at terminologieserver.nl is needed)")
    body = urllib.parse.urlencode({"grant_type": "password", "client_id": "cli_client",
                                   "username": user, "password": pwd}).encode()
    req = urllib.request.Request(NTS_TOKEN_URL, data=body, headers={"User-Agent": "sim-on-fhir-sync/1.0"})
    try:
        with urllib.request.urlopen(req, timeout=TIMEOUT) as r:
            _NTS_TOKEN["t"] = json.loads(r.read().decode("utf-8"))["access_token"]
    except urllib.error.HTTPError as e:
        try:
            why = json.loads(e.read().decode("utf-8")).get("error_description", "")
        except (ValueError, OSError):
            why = ""
        raise SyncError(f"NTS sign-in failed (HTTP {e.code}{': ' + why if why else ''})")
    except (urllib.error.URLError, TimeoutError, OSError, KeyError, ValueError) as e:
        raise SyncError(f"NTS sign-in failed: {type(e).__name__}")
    return _NTS_TOKEN["t"]


def bearer(entry):
    if entry and entry.get("source") == "nts":
        return nts_token()
    env = entry.get("tokenEnv") if entry else None
    if env:
        token = os.environ.get(env)
        if not token:
            raise SyncError(f"environment variable {env} is not set")
        return token
    return None


def get_json(url, entry=None):
    req = urllib.request.Request(url, headers={"Accept": "application/fhir+json, application/json",
                                               "User-Agent": "sim-on-fhir-sync/1.0"})
    token = bearer(entry)
    if token:
        req.add_header("Authorization", f"Bearer {token}")
    for attempt in (1, 2):
        try:
            with urllib.request.urlopen(req, timeout=TIMEOUT) as r:
                return json.loads(r.read().decode("utf-8"))
        except urllib.error.HTTPError as e:
            if e.code in (404, 410):
                raise NotFound(f"HTTP {e.code} for {url}")
            raise SyncError(f"HTTP {e.code} for {url}")
        except (urllib.error.URLError, TimeoutError, OSError) as e:
            if attempt == 2:
                raise SyncError(f"cannot reach {url}: {e}")


def effective_version(canonical):
    """'...--20250714064425' -> '2025-07-14T06:44:25' (the ART-DECOR effective date), or ''."""
    eff = split_decor(canonical)[1] or ""
    if not re.fullmatch(r"\d{14}", eff):
        return ""
    return f"{eff[0:4]}-{eff[4:6]}-{eff[6:8]}T{eff[8:10]}:{eff[10:12]}:{eff[12:14]}"


def resource_version(entry, r):
    if entry["type"] != "ValueSet" and entry["source"] == "decor":
        return effective_version(r["url"])
    return r.get("version", "")


def split_decor(canonical):
    """'http://decor.../<Type>/<oid>[--<effective>]' -> (oid, effective or None)."""
    last = canonical.rstrip("/").split("/")[-1]
    oid, _, eff = last.partition("--")
    return oid, eff or None


def unpinned(canonical):
    return canonical.split("|")[0].split("--")[0]


def is_intensional(vs):
    """True when the ValueSet cannot be enumerated from its definition alone (filters, ECL, nested sets)."""
    for inc in vs.get("compose", {}).get("include", []):
        if inc.get("filter") or inc.get("valueSet"):
            return True
        if "fhir_vs" in inc.get("system", ""):
            return True
    return not vs.get("compose", {}).get("include")


# ---------------------------------------------------------------------------
def latest(entry, full=False):
    """The source's current ValueSet for an entry: (pinned canonical, version, resource).

    Without `full`, a FHIR server is asked for metadata only (_elements), so a version
    check does not transfer the codes. ART-DECOR ignores _elements and _summary and
    sends no ETag, so there the resource itself is the smallest answer.
    """
    t = entry["type"]
    if entry["source"] == "decor":
        oid, _ = split_decor(entry["canonical"])
        r = get_json(f"{entry['base']}/{t}/{oid}?_format=json", entry)
        return r["url"], resource_version(entry, r), r
    base = unpinned(entry["canonical"])
    params = {"url": base, "_sort": "-date", "_count": "1"}
    if not full:
        params["_elements"] = "url,version,date"
    q = urllib.parse.urlencode(params)
    b = get_json(f"{entry['base']}/{t}?{q}", entry)
    if not b.get("entry"):
        raise SyncError(f"{base} not found on {entry['base']}")
    r = b["entry"][0]["resource"]
    return base, r.get("version", ""), r


def pinned_fetch(entry):
    if entry["source"] == "decor":
        oid, eff = split_decor(entry["canonical"])
        vid = f"{oid}--{eff}" if eff else oid
        return get_json(f"{entry['base']}/{entry['type']}/{vid}?_format=json", entry)
    q = urllib.parse.urlencode({"url": unpinned(entry["canonical"]), "version": entry["version"]})
    b = get_json(f"{entry['base']}/{entry['type']}?{q}", entry)
    if not b.get("entry"):
        raise SyncError(f"{entry['canonical']} version {entry['version']} not found")
    return b["entry"][0]["resource"]


def out_file(entry):
    """Where an entry's pinned resource is stored. ART-DECOR: the versioned id, as _fetchValueSets.ps1 names it."""
    if entry["source"] == "decor":
        oid, eff = split_decor(entry["canonical"])
        name = f"{oid}--{eff}" if eff else oid
    else:
        name = entry["key"]
    return OUT_DIR / (f"{entry['type']}-" + re.sub(r"[^a-zA-Z0-9._-]", "-", name) + ".json")


def is_current(entry, f):
    """Is the stored file already the pinned version? Then it is not downloaded again."""
    if not f.exists():
        return False
    if entry["source"] == "decor":
        return True  # the file name carries the effective date
    try:
        return json.loads(f.read_text(encoding="utf-8")).get("version") == entry["version"]
    except (OSError, ValueError):
        return False


def fix_contained_ids(r):
    """ART-DECOR can export a contained resource whose id is several ids separated by spaces (a value set
    reused by several items). A FHIR id has no spaces, and the IG Publisher names a page after it, which makes
    Jekyll fail. Keep the first id and point every '#old' reference at it."""
    renamed = {}
    for c in r.get("contained", []):
        old = c.get("id", "")
        if re.search(r"\s", old):
            c["id"] = old.split()[0]
            renamed["#" + old] = "#" + c["id"]
    if not renamed:
        return r

    def walk(x):
        if isinstance(x, dict):
            return {k: walk(v) for k, v in x.items()}
        if isinstance(x, list):
            return [walk(v) for v in x]
        return renamed.get(x, x) if isinstance(x, str) else x
    return walk(r)


def write_vs(entry, r):
    r = fix_contained_ids(r)
    OUT_DIR.mkdir(parents=True, exist_ok=True)
    f = out_file(entry)
    f.write_text(json.dumps(r, indent=2, ensure_ascii=False) + "\n", encoding="utf-8", newline="\n")
    return f


# ---------------------------------------------------------------------------
# NZa code tables (source nza): DBC-diagnoses and zorgactiviteiten with their validity periods
def cache_file(entry):
    """The FHIR CodeSystems converted from an NZa table, as one Bundle: terminology-cache/<key>-<version>.json
    (not committed; the full tables are only validation input)."""
    return CACHE_DIR / f"{entry['key']}-{entry['version']}.json"


def _nza_date(s):
    s = (s or "").strip()
    if not s:
        return None
    if not re.fullmatch(r"\d{8}", s):
        raise SyncError(f"unexpected date {s!r} in the NZa table")
    return f"{s[0:4]}-{s[4:6]}-{s[6:8]}"


def get_bytes(url):
    req = urllib.request.Request(url, headers={"User-Agent": "sim-on-fhir-sync/1.0"})
    for attempt in (1, 2):
        try:
            with urllib.request.urlopen(req, timeout=TIMEOUT * 4) as r:
                return r.headers.get("Content-Disposition", ""), r.read()
        except urllib.error.HTTPError as e:
            raise SyncError(f"HTTP {e.code} for {url}")
        except (urllib.error.URLError, TimeoutError, OSError) as e:
            if attempt == 2:
                raise SyncError(f"cannot reach {url}: {e}")


def nza_rows(entry):
    """(file name, rows) of the csv in the pinned NZa zip; fails when the zip holds another version than pinned."""
    disposition, data = get_bytes(f"{entry['base']}?identifier={entry['puc']}&versienummer=1")
    try:
        z = zipfile.ZipFile(io.BytesIO(data))
    except zipfile.BadZipFile:
        raise SyncError(f"{entry['puc']} is not a zip file ({disposition or 'no file name'})")
    names = [n for n in z.namelist() if n.lower().endswith(".csv")]
    if len(names) != 1:
        raise SyncError(f"{entry['puc']}: expected one csv in the zip, found {names}")
    name = names[0]
    if f"v{entry['version']}" not in name:
        raise SyncError(f"{entry['puc']} holds '{name}', not version v{entry['version']}")
    raw = z.read(name)
    try:
        text = raw.decode("utf-8-sig")
    except UnicodeDecodeError:
        text = raw.decode("cp1252", errors="replace")  # the NZa writes Windows-1252
    return name, list(csv.DictReader(io.StringIO(text), delimiter=";"))


def _column(row, *names):
    for n in names:
        if n in row:
            return (row[n] or "").strip()
    raise SyncError(f"column {names[0]!r} not found in the NZa table (columns: {', '.join(row)})")


def nza_fetch(entry):
    """Convert a pinned NZa table into FHIR CodeSystems (one per specialism for DBC-diagnoses), kept as a Bundle."""
    name, rows = nza_rows(entry)
    systems = {}
    for row in rows:
        if entry["table"].startswith("typeringslijst-"):
            # As 1 = zorgtype, 2 zorgvraag, 3 diagnose, 4 behandeling
            if _column(row, "As code") != TYPERING_AS[entry["table"]]:
                continue
            spec = _column(row, "Specialisme code AGB")
            if "{specialisme}" in entry["canonical"]:  # one code system per specialism (diagnoses)
                system, label = entry["canonical"].replace("{specialisme}", str(int(spec))), spec
            else:  # the same codes in every specialism (zorgtype): one code system, rows merged
                system, label = entry["canonical"], ""
            code = _column(row, "Component Code")
            display = _column(row, "Component omschrijving lang") or _column(row, "Component omschrijving kort")
            start, end = _column(row, "Ingangsdatum"), _column(row, "Afloopdatum")
        else:
            system, label = entry["canonical"], ""
            code = _column(row, "Zorgactiviteit_code")
            display = _column(row, "Zorgactiviteit_omschrijving")
            start, end = _column(row, "Ingangsdatum"), _column(row, "Einddatum")
        if not code:
            continue
        s = systems.setdefault(system, {"label": label, "concepts": {}})
        period = [_nza_date(start), _nza_date(end), display]
        if period not in s["concepts"].setdefault(code, []):  # merged specialisms repeat the same rows
            s["concepts"][code].append(period)
    if not systems:
        raise SyncError(f"no codes found in '{name}'")
    bundle = {"resourceType": "Bundle", "type": "collection",
              "entry": [{"resource": nza_codesystem(entry, system, s["label"], s["concepts"], name)}
                        for system, s in sorted(systems.items())]}
    CACHE_DIR.mkdir(parents=True, exist_ok=True)
    f = cache_file(entry)
    f.write_text(json.dumps(bundle, ensure_ascii=False) + "\n", encoding="utf-8", newline="\n")
    return f, sum(len(s["concepts"]) for s in systems.values())


CONCEPT_PROPERTIES = "http://hl7.org/fhir/concept-properties"
PREVIOUS_DESCRIPTION = "eerdere NZa-omschrijving"  # designation.use.display of an older description


def nza_codesystem(entry, system, label, concepts, file_name):
    """One complete FHIR CodeSystem from the rows of an NZa table. Per concept: the current description
    as display, older descriptions as designations, the first start date (effectiveDate), the last end
    date (retirementDate) and the status on the day of conversion."""
    import datetime
    today = datetime.date.today().isoformat()
    what = {"typeringslijst-diagnose": f"DBC-diagnosen specialisme {label}",
            "typeringslijst-zorgtype": "Zorgtypen", "zorgactiviteiten": "Zorgactiviteiten"}[entry["table"]]
    cid = entry["key"] + (f"-{label}" if label else "")
    out = []
    for code, periods in sorted(concepts.items()):
        periods.sort(key=lambda p: (p[0] or "", p[1] or "9999"))
        start, display = periods[0][0], periods[-1][2]
        end = None if any(p[1] is None for p in periods) else max(p[1] for p in periods)
        c = {"code": code, "display": display}
        older = []
        for _, _, d in periods[:-1]:
            if d and d != display and d not in older:
                older.append(d)
        if older:
            c["designation"] = [{"use": {"display": PREVIOUS_DESCRIPTION}, "value": d} for d in older]
        props = [{"code": "effectiveDate", "valueDateTime": start}] if start else []
        if end:
            props.append({"code": "retirementDate", "valueDateTime": end})
        props.append({"code": "status", "valueCode": "retired" if end and end < today else "active"})
        c["property"] = props
        out.append(c)
    return {
        "resourceType": "CodeSystem", "id": cid, "url": system, "version": entry["version"],
        "name": "".join(w[:1].upper() + w[1:] for w in re.split(r"[^A-Za-z0-9]+", cid) if w),
        "title": f"{what} (NZa)", "status": "active", "experimental": False,
        "publisher": "Nederlandse Zorgautoriteit (NZa)",
        "description": f"{what} uit het NZa dbc-pakket, bestand '{file_name}' ({entry['puc']}). "
                       f"Omgezet door _syncDefinitions.py. De OID is een aanname.",
        "caseSensitive": True, "content": "complete", "count": len(out),
        "property": [
            {"code": "effectiveDate", "uri": f"{CONCEPT_PROPERTIES}#effectiveDate", "type": "dateTime",
             "description": "Eerste ingangsdatum van de code in de NZa-tabel"},
            {"code": "retirementDate", "uri": f"{CONCEPT_PROPERTIES}#retirementDate", "type": "dateTime",
             "description": "Laatste afloopdatum van de code in de NZa-tabel (ontbreekt: nog geldig)"},
            {"code": "status", "uri": f"{CONCEPT_PROPERTIES}#status", "type": "code",
             "description": "active of retired, op de dag van omzetten"}],
        "concept": out}


def lookup(entry, code):
    """CodeSystem/$lookup of one code on the entry's server.

    Returns dict(found, display, designations, inactive, message). Raises SyncError when the
    server cannot answer (unreachable, no sign-in, 5xx), so the code stays not validated."""
    params = {"system": entry["canonical"], "code": code}
    if entry.get("version"):
        params["version"] = entry["version"]
    url = f"{entry['base']}/CodeSystem/$lookup?" + urllib.parse.urlencode(params)
    req = urllib.request.Request(url, headers={"Accept": "application/fhir+json, application/json",
                                               "User-Agent": "sim-on-fhir-sync/1.0"})
    token = bearer(entry)
    if token:
        req.add_header("Authorization", f"Bearer {token}")
    try:
        with urllib.request.urlopen(req, timeout=TIMEOUT) as r:
            body = json.loads(r.read().decode("utf-8"))
    except urllib.error.HTTPError as e:
        if e.code in (400, 404, 422):  # the server answered: the code is not in the code system
            try:
                oo = json.loads(e.read().decode("utf-8"))
                msg = "; ".join(i.get("diagnostics") or i.get("details", {}).get("text", "") for i in oo.get("issue", []))
            except (ValueError, OSError):
                msg = ""
            return dict(found=False, display=None, designations=[], inactive=False, message=msg or f"HTTP {e.code}")
        raise SyncError(f"HTTP {e.code} for {url}")
    except (urllib.error.URLError, TimeoutError, OSError, ValueError) as e:
        raise SyncError(f"cannot reach {entry['base']}: {e}")
    if body.get("resourceType") != "Parameters":  # e.g. ART-DECOR answers $lookup with a search Bundle
        raise SyncError(f"{entry['base']} does not support CodeSystem/$lookup (answered with {body.get('resourceType')})")
    out = dict(found=True, display=None, designations=[], inactive=False, message="")
    for prm in body.get("parameter", []):
        name = prm.get("name")
        if name == "display":
            out["display"] = prm.get("valueString")
        elif name == "designation":
            out["designations"] += [x.get("valueString") for x in prm.get("part", []) if x.get("name") == "value"]
        elif name == "property":
            parts = {x.get("name"): x for x in prm.get("part", [])}
            pc = parts.get("code", {}).get("valueCode")
            val = parts.get("value", {})
            if pc == "inactive" and val.get("valueBoolean") is True:
                out["inactive"] = True
            if pc in ("status", "STATUS") and str(val.get("valueCode", val.get("valueString", ""))).upper() in (
                    "RETIRED", "DEPRECATED", "INACTIVE"):
                out["inactive"] = True
    return out


def validate_code(entry, system, code):
    """ValueSet/$validate-code of one code against a registered ValueSet on the entry's server.

    Returns True or False (the result parameter). Raises SyncError when the server cannot answer."""
    params = {"url": entry["canonical"], "system": system, "code": code}
    if entry.get("version") and entry.get("source") != "decor":
        params["valueSetVersion"] = entry["version"]
    url = f"{entry['base']}/ValueSet/$validate-code?" + urllib.parse.urlencode(params)
    req = urllib.request.Request(url, headers={"Accept": "application/fhir+json, application/json",
                                               "User-Agent": "sim-on-fhir-sync/1.0"})
    token = bearer(entry)
    if token:
        req.add_header("Authorization", f"Bearer {token}")
    try:
        with urllib.request.urlopen(req, timeout=TIMEOUT) as r:
            body = json.loads(r.read().decode("utf-8"))
    except urllib.error.HTTPError as e:
        raise SyncError(f"HTTP {e.code} for {url}")
    except (urllib.error.URLError, TimeoutError, OSError, ValueError) as e:
        raise SyncError(f"cannot reach {entry['base']}: {e}")
    result = next((p.get("valueBoolean") for p in body.get("parameter", []) if p.get("name") == "result"), None)
    if body.get("resourceType") != "Parameters" or result is None:
        raise SyncError(f"{entry['base']} does not support ValueSet/$validate-code "
                        f"(answered with {body.get('resourceType')})")
    return result


# ---------------------------------------------------------------------------
# Resolving a canonical: ART-DECOR, then the NTS, then FALLBACK
# ---------------------------------------------------------------------------
class NotFound(SyncError):
    """The source answered: it does not have the definition (unlike SyncError: could not ask)."""


def resolve(url, rtype):
    """Find a definition that is not in this repository or its packages and pin it.

    Returns (lock entry, the downloaded resource or None). Raises NotFound when no source has it,
    SyncError when a source could not be asked (unreachable, no sign-in)."""
    if rtype not in TYPES:
        raise SyncError(f"unknown type {rtype}")
    plain = unversioned(url)
    if is_decor(url):
        e = dict(type=rtype, source="decor", base=DECOR_BASE, canonical=url, version="")
        try:
            r = pinned_fetch(e) if split_decor(url)[1] else latest(e)[2]
        except NotFound:
            r = None
        if r and r.get("resourceType") not in (rtype, "OperationOutcome"):
            raise NotFound(f"{url} is a {r.get('resourceType')} on ART-DECOR, not a {rtype}")
        if r and r.get("resourceType") == rtype:
            e["canonical"] = r.get("url") or url
            e["version"] = resource_version(e, r)
            e["mode"] = "reference" if rtype == "ValueSet" and is_intensional(r) else "download"
            return e, r
        try:  # not on ART-DECOR: the next source
            return resolve_nts(plain, rtype)
        except NotFound:
            raise NotFound(f"{url} is not on ART-DECOR or the NTS")
    return resolve_nts(url, rtype)


def resolve_nts(url, rtype):
    """resolve() for a canonical that is not on ART-DECOR: FALLBACK, else the NTS."""
    plain = unversioned(url)
    if rtype == "CodeSystem" and plain in FALLBACK:
        return dict(type=rtype, source="fhir", base=FALLBACK[plain], canonical=plain, version="", mode="lookup"), None
    e = dict(type=rtype, source="nts", base=NTS_BASE, canonical=plain, version="")
    if "fhir_vs=" in url:  # an implicit value set (e.g. a SNOMED ECL query): no resource, no version
        if rtype != "ValueSet":
            raise NotFound(f"{url} is an implicit value set, not a {rtype}")
        return dict(e, canonical=url, mode="reference"), None
    if rtype == "CodeSystem":  # checked per code with $lookup: only make sure the NTS has it
        q = urllib.parse.urlencode({"url": plain, "_elements": "url,version", "_count": "1"})
        if not get_json(f"{NTS_BASE}/CodeSystem?{q}", e).get("entry"):
            raise NotFound(f"{plain} is not on ART-DECOR or the NTS")
        return dict(e, mode="lookup"), None
    if "|" in url:
        e["version"] = url.split("|", 1)[1]
        try:
            r = pinned_fetch(e)
        except SyncError as ex:
            if "not found" in str(ex):
                raise NotFound(f"{url} is not on the NTS")
            raise
    else:
        try:
            _, e["version"], r = latest(e, full=True)
        except SyncError as ex:
            if "not found" in str(ex):
                raise NotFound(f"{plain} is not on ART-DECOR or the NTS")
            raise
    e["mode"] = "reference" if rtype == "ValueSet" and is_intensional(r) else "download"
    return e, r


class Registry:
    """The external definitions of one run: the lock, extended with every canonical that is met for the
    first time (pinned to the version its source has now), and the downloaded copies.

    offline: no server is asked; a canonical that is not locked stays unresolved.
    frozen:  the lock may not grow (CI): a canonical that is not locked is an error to fix locally."""

    def __init__(self, offline=False, frozen=False):
        self.lock = load_lock()
        self.offline, self.frozen = offline, frozen
        self.used, self.added, self.failed, self._res = set(), [], {}, {}

    def get(self, url, rtype):
        """The lock entry of a canonical, resolved and pinned when it is new; None when it could not be
        resolved (why(url) says why)."""
        k = unversioned(url)
        e = self.lock.get(k)
        if e:
            if e["type"] != rtype:
                self.failed[k] = (True, f"{k} is locked as a {e['type']}, not a {rtype}")
                return None
            self.used.add(k)
            return e
        if k in self.failed:
            return None
        if self.offline:
            self.failed[k] = (False, f"offline, and {k} is not in {LOCK_FILE.name} yet")
            return None
        if self.frozen:
            self.failed[k] = (True, f"{k} is not in {LOCK_FILE.name}; run the generator locally "
                                    f"(with NTS access) and commit the lock")
            return None
        try:
            e, r = resolve(url, rtype)
        except NotFound as ex:
            self.failed[k] = (True, str(ex))
            return None
        except SyncError as ex:
            self.failed[k] = (False, str(ex))
            return None
        e["key"] = key_of(k)
        self.lock[k] = e
        self.used.add(k)
        self.added.append(k)
        if r is not None and e["mode"] == "download":
            write_vs(e, r)
            self._res[k] = fix_contained_ids(r)
        print(f"  pinned {k}: {e['source']}, {e['version'] or 'no version'}, {e['mode']}")
        return e

    def why(self, url):
        """(definitive, message) for a canonical that could not be resolved, or None."""
        return self.failed.get(unversioned(url))

    def resource(self, e):
        """The downloaded copy of a locked definition (mode download), fetched when it is missing."""
        k = unversioned(e["canonical"])
        if k in self._res:
            return self._res[k]
        if e.get("mode") != "download":
            return None
        f = out_file(e)
        if not is_current(e, f):
            if self.offline:
                return None
            try:
                write_vs(e, pinned_fetch(e))
            except SyncError as ex:
                self.failed.setdefault(k, (False, f"cannot download {e['canonical']}: {ex}"))
                return None
        self._res[k] = json.loads(f.read_text(encoding="utf-8"))
        return self._res[k]

    def validate_code(self, e, system, code):
        """ValueSet/$validate-code for a locked value set that cannot be expanded here. ART-DECOR has no
        $validate-code, so a value set from ART-DECOR is asked from the NTS (the next source)."""
        if e["source"] == "decor":
            e = dict(e, source="nts", base=NTS_BASE)
        return validate_code(e, system, code)

    def save(self, prune=False):
        """Write the lock; with prune, without the definitions this run did not use. True when it changed."""
        if prune:
            self.lock = {k: v for k, v in self.lock.items() if k in self.used}
        return save_lock(self.lock)


# ---------------------------------------------------------------------------
def cmd_fetch(args):
    failed = 0
    force = getattr(args, "force", False)
    for e in load_nza():
        if not force and cache_file(e).exists():
            print(f"  {e['key']}: already downloaded ({e['version']})")
            continue
        try:
            f, n = nza_fetch(e)
            print(f"  {e['key']}: {f.relative_to(ROOT)} ({n} codes)")
        except SyncError as ex:
            failed += 1
            print(f"  {e['key']}: FAILED - {ex}")
    for k, e in sorted(load_lock().items()):
        if e["mode"] != "download":
            continue
        if not force and is_current(e, out_file(e)):
            print(f"  {k}: already downloaded ({e['version']})")
            continue
        try:
            f = write_vs(e, pinned_fetch(e))
            print(f"  {k}: {f.relative_to(ROOT)}")
        except SyncError as ex:
            failed += 1
            print(f"  {k}: FAILED - {ex}")
    return 1 if failed and args.strict else 0


def _codesystems_of(target):
    """(label, [CodeSystem]) for `show`: an NZa table by key, or a locked CodeSystem by canonical."""
    nza = {e["key"]: e for e in load_nza()}
    if target in nza:
        f = cache_file(nza[target])
        if not f.exists():
            raise SyncError(f"'{target}' is not downloaded: run py -3 _syncDefinitions.py fetch")
        return "", [x["resource"] for x in json.loads(f.read_text(encoding="utf-8"))["entry"]]
    lock = load_lock()
    e = lock.get(unversioned(target))
    if not e or e["type"] != "CodeSystem":
        known = list(nza) + [k for k, v in lock.items() if v["type"] == "CodeSystem"]
        raise SyncError(f"'{target}' is neither an NZa table nor a locked CodeSystem (known: {', '.join(known) or 'none'})")
    if e["mode"] == "download":
        f = out_file(e)
        if not f.exists():
            raise SyncError(f"'{target}' is not downloaded: run py -3 _syncDefinitions.py fetch")
        return "", [json.loads(f.read_text(encoding="utf-8"))]
    f = CACHE_DIR / f"CodeSystem-lookup-{e['key']}.json"
    if not f.exists():
        return f"  {target}: looked up per code on {e['base']}; nothing looked up yet", []
    return f"  {target}: only the codes looked up so far (fragment)", [json.loads(f.read_text(encoding="utf-8"))]


def cmd_show(args):
    """List the codes of an NZa table or a locked CodeSystem, as the generator validates against them."""
    note, systems = _codesystems_of(args.target)
    if note:
        print(note)
    text = (args.text or "").lower()
    shown = 0
    for cs in systems:
        rows = []
        for c in cs.get("concept", []):
            props = {p["code"]: next((v for k, v in p.items() if k.startswith("value")), None)
                     for p in c.get("property", [])}
            hay = f"{cs['url']} {c['code']} {c.get('display', '')}".lower()
            if text and text not in hay:
                continue
            valid = f"{props.get('effectiveDate') or '?'} to {props.get('retirementDate') or 'now'}"
            status = props.get("status") or ("inactive" if props.get("inactive") else "")
            rows.append((c["code"], valid, status, c.get("display", "")))
        if not rows:
            continue
        print(f"\n{cs.get('title') or cs.get('id')}  {cs['url']}  (version {cs.get('version', '-')}, {len(rows)} codes)")
        w = max(len(r[0]) for r in rows)
        for code, valid, status, display in rows:
            print(f"  {code:<{w}}  {valid:<26}  {status:<8}  {display}")
        shown += len(rows)
    if systems and not shown:
        print(f"  no codes{' matching ' + repr(args.text) if args.text else ''}")
    return 0


def _pinnable(e):
    """Whether a lock entry has a version that can move on (not a $lookup code system or implicit value set)."""
    return e["mode"] != "lookup" and "fhir_vs=" not in e["canonical"]


def cmd_check(args):
    drift = err = 0
    for e in load_nza():
        print(f"  {e['key']}: NZa has no version API; pinned v{e['version']} ({e['puc']}), "
              f"compare by hand with the current dbc-pakket on puc.overheid.nl")
    for k, e in sorted(load_lock().items()):
        if not _pinnable(e):
            print(f"  {k}: {'checked per code' if e['mode'] == 'lookup' else 'implicit value set'}, nothing to check")
            continue
        try:
            canon, ver, _ = latest(e)
        except SyncError as ex:
            err += 1
            print(f"  {k}: UNREACHABLE - {ex}")
            continue
        if canon == e["canonical"] and ver == e["version"]:
            print(f"  {k}: up to date ({e['version']})")
        else:
            drift += 1
            print(f"  {k}: OUTDATED  locked {e['version']}  ->  source {ver}")
    print(f"{drift} outdated, {err} unreachable")
    return 1 if drift or err else 0


def cmd_update(args):
    lock = load_lock()
    wanted = {unversioned(c) for c in args.canonical}
    unknown = wanted - set(lock)
    if unknown:
        raise SyncError(f"not in {LOCK_FILE.name}: {', '.join(sorted(unknown))}")
    changed = []
    for k, e in sorted(lock.items()):
        if (wanted and k not in wanted) or not _pinnable(e):
            continue
        try:
            new, r = resolve(k, e["type"])  # the canonical without version: the latest
        except SyncError as ex:
            print(f"  {k}: UNREACHABLE - {ex}")
            continue
        if new["canonical"] == e["canonical"] and new["version"] == e["version"]:
            continue
        print(f"  {k}: {e['version']} -> {new['version']}" + (f" (now {new['mode']})" if new["mode"] != e["mode"] else ""))
        lock[k] = dict(new, key=e["key"])
        if r is not None and new["mode"] == "download":
            write_vs(lock[k], r)
        changed.append(k)
    if changed:
        save_lock(lock)
        print(f"Updated {len(changed)}.\nNow run: py -3 _generateFromDefinitions.py   (pins changed)")
    else:
        print("Nothing to update.")
    return 0


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)
    f = sub.add_parser("fetch")
    f.add_argument("--strict", action="store_true", help="exit 1 when a download fails")
    f.add_argument("--force", action="store_true", help="download again even when the pinned version is already present")
    sh = sub.add_parser("show", help="list the codes of an NZa table or a locked CodeSystem")
    sh.add_argument("target", help="key in nza-tables.yaml (e.g. nza-zorgtype) or the canonical of a locked CodeSystem")
    sh.add_argument("text", nargs="?", help="only codes whose code, display or system contains this text")
    sub.add_parser("check")
    u = sub.add_parser("update")
    u.add_argument("canonical", nargs="*", help="only these locked definitions (default: all)")
    args = ap.parse_args()
    import _log
    _log.install()
    try:
        sys.exit({"fetch": cmd_fetch, "show": cmd_show, "check": cmd_check, "update": cmd_update}[args.cmd](args))
    except SyncError as e:
        sys.exit(f"ERROR: {e}")


if __name__ == "__main__":
    main()
