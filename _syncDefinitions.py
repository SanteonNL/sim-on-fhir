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
  5. ART-DECOR  a CodeSystem that the NTS does not have either, whose canonical is one of
     project    the code systems of the ART-DECOR project DECOR_PROJECT (san-gen: its
                canonical URI, else urn:oid:<oid>): downloaded like a definition on
                ART-DECOR, the lock entry has its OID in decor_id
Code systems that no FHIR server offers (the NZa dbc-pakket, CIBG Farmatec) are made by
FENIX (the separate fenix repository) as complete FHIR CodeSystems. A copy of them is
committed in terminology/fenix/<source>/; `fenix` refreshes that copy from FENIX's latest
conformance output. They are never locked: the committed copy is the pin.

The pinned version of every resolved canonical is kept in terminology-lock.json
(committed, like a package-lock): the first run that meets a canonical pins the version
the source has then; after that it stays until `update`. The downloaded copies live in
input/resources/ (what the IG renders) and terminology-cache/ (validation input); both
are rebuilt from the lock and terminology/fenix/ by `fetch` and not committed.

  py -3 _syncDefinitions.py fetch     download every locked definition marked "download"
                                    into input/resources/ and copy the FENIX CodeSystems
                                    there (for the IG); --force downloads again
  py -3 _syncDefinitions.py check     ask the source for the latest version of every
                                    locked definition; exit 1 when one has moved on
  py -3 _syncDefinitions.py update [canonical ...]
                                    move locked definitions to the latest version and
                                    download them; then regenerate
  py -3 _syncDefinitions.py show <FENIX id | canonical> [text]
                                    list the codes of a FENIX CodeSystem (id, url, or
                                    an id prefix such as nza-dbc-diagnose) or of a
                                    locked CodeSystem as the generator validates
                                    against them; `text` filters on code, display or system
  py -3 _syncDefinitions.py fenix [conformance folder]
                                    copy the CodeSystems of FENIX (default: the latest
                                    ../fenix/output/<run>/conformance/) into
                                    terminology/fenix/; then commit and regenerate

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
  decor_id   only for a CodeSystem of the ART-DECOR project (5.): its OID, as the
             canonical is not an ART-DECOR address

FENIX (run in the fenix repository first):
  go run ./cmd/fenix -config config/sim-on-fhir-package.yaml -cmd load nza
  go run ./cmd/fenix -config config/sim-on-fhir-package.yaml -cmd load cibg
  go run ./cmd/fenix -config config/sim-on-fhir-package.yaml -cmd conformance nza cibg
Every code carries its validity (effectiveDate, retirementDate, status) and older
descriptions as designations ("eerdere NZa-omschrijving", "eerdere CIBG-omschrijving").

Standard library only.
"""

import argparse
import datetime
import json
import os
import re
import sys
import time
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path

ROOT = Path(__file__).resolve().parent
FENIX_DIR = ROOT / "terminology" / "fenix"  # committed: <source>/CodeSystem-<id>.json
FENIX_OUTPUT = ROOT.parent / "fenix" / "output"
FENIX_SOURCES = ("nza", "cibg")
LOCK_FILE = ROOT / "terminology-lock.json"
OUT_DIR = ROOT / "input" / "resources"
DECOR_HOSTS = ("decor.nictiz.nl",)
DECOR_BASE = "https://decor.nictiz.nl/fhir/4.0/public"  # serves every project's definitions by id, whatever the project
DECOR_API = "https://decor.nictiz.nl/exist/apps/api"
DECOR_PROJECT = "san-gen-"  # its CodeSystems are found by their own canonical (resolution step 5)
DECOR_SKIP = {"cancelled", "deprecated", "rejected"}
NTS_BASE = "https://terminologieserver.nl/fhir"
# Code systems the NTS does not serve, with the server that checks them per code ($lookup)
FALLBACK = {"http://unitsofmeasure.org": "https://tx.fhir.org/r4"}
TYPES = ("ValueSet", "Questionnaire", "CodeSystem")
CACHE_DIR = ROOT / "terminology-cache"
NTS_TOKEN_URL = "https://terminologieserver.nl/authorisation/auth/realms/nictiz/protocol/openid-connect/token"
TIMEOUT = 30


class SyncError(Exception):
    pass


def load_dotenv(path=ROOT / ".env"):
    """KEY=value lines from .env (not committed) as environment variables, e.g. NTS_USERNAME and
    NTS_PASSWORD; a variable that is already set wins."""
    try:
        lines = path.read_text(encoding="utf-8-sig").splitlines()  # -sig: a BOM must not stick to the first key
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
        if not os.environ.get(k.strip()):  # an empty variable in the environment does not win
            os.environ[k.strip()] = v


load_dotenv()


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


LOCK_FIELDS = ("type", "source", "base", "canonical", "version", "mode", "key", "decor_id")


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
NTS_RETRY_AFTER = 60  # seconds before signing in again after a failure that was not the credentials


class SignInRefused(SyncError):
    """The NTS refused the credentials: not tried again in this run, repeated failures can lock the account."""


def nts_token():
    """Bearer token for the Nationale Terminologieserver (OpenID password grant, as HipsETL does). A refused
    sign-in is final for the run; after any other failure (network, server) it is tried again after
    NTS_RETRY_AFTER seconds, so that a long-running process such as _codeUI.py recovers."""
    if "t" in _NTS_TOKEN:
        return _NTS_TOKEN["t"]
    if "error" in _NTS_TOKEN:
        msg, final, when = _NTS_TOKEN["error"]
        if final or time.monotonic() - when < NTS_RETRY_AFTER:
            raise SyncError(msg)
        del _NTS_TOKEN["error"]
    try:
        return _nts_sign_in()
    except SyncError as e:
        _NTS_TOKEN["error"] = (str(e), isinstance(e, SignInRefused), time.monotonic())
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
        refused = e.code in (400, 401)  # invalid_grant: wrong user name or password, or the account is locked
        raise (SignInRefused if refused else SyncError)(
            f"NTS sign-in failed (HTTP {e.code}{': ' + why if why else ''})"
            + (". Check NTS_USERNAME / NTS_PASSWORD in .env and restart." if refused else ""))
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


def fetch_json(url, entry=None):
    """GET url as JSON with the entry's bearer token. The NTS token expires after some minutes: on a 401
    with a token that was kept, sign in again once. Raises urllib's errors as they come."""
    for again in (False, True):
        req = urllib.request.Request(url, headers={"Accept": "application/fhir+json, application/json",
                                                   "User-Agent": "sim-on-fhir-sync/1.0"})
        token = bearer(entry)
        if token:
            req.add_header("Authorization", f"Bearer {token}")
        try:
            with urllib.request.urlopen(req, timeout=TIMEOUT) as r:
                return json.loads(r.read().decode("utf-8"))
        except urllib.error.HTTPError as e:
            if e.code == 401 and not again and entry and entry.get("source") == "nts" and _NTS_TOKEN.get("t") == token:
                _NTS_TOKEN.pop("t", None)
                continue
            raise


# ART-DECOR down: after a timeout, a connection error or a 5xx it is not asked again for DECOR_RETRY_AFTER
# seconds; every call in that window fails at once, so that a page or a generator run does not wait 2 x
# TIMEOUT per definition.
DECOR_RETRY_AFTER = 60
_DECOR_DOWN = {}  # "since": monotonic time of the failure, "why": its message


def decor_unreachable():
    """The reason ART-DECOR counts as unreachable now, or None."""
    since = _DECOR_DOWN.get("since")
    if since is not None and time.monotonic() - since < DECOR_RETRY_AFTER:
        return _DECOR_DOWN["why"]
    return None


def decor_check(url):
    """Raise SyncError at once when url is on ART-DECOR and ART-DECOR is down."""
    if urllib.parse.urlparse(url).hostname in DECOR_HOSTS:
        why = decor_unreachable()
        if why:
            left = int(DECOR_RETRY_AFTER - (time.monotonic() - _DECOR_DOWN["since"])) + 1
            raise SyncError(f"ART-DECOR is not reachable ({why}); asked again in {left} s")


def decor_result(url, error=None):
    """Note the outcome of a call to url: an error (unreachable, 5xx) marks ART-DECOR down, success up."""
    if urllib.parse.urlparse(url).hostname not in DECOR_HOSTS:
        return
    if error:
        _DECOR_DOWN.update(since=time.monotonic(), why=error)
    else:
        _DECOR_DOWN.clear()


def get_json(url, entry=None):
    decor_check(url)
    attempts = (1,) if urllib.parse.urlparse(url).hostname in DECOR_HOSTS else (1, 2)
    for attempt in attempts:
        try:
            body = fetch_json(url, entry)
            decor_result(url)
            return body
        except urllib.error.HTTPError as e:
            if e.code >= 500:
                decor_result(url, f"HTTP {e.code}")
            else:
                decor_result(url)
            if e.code in (404, 410):
                raise NotFound(f"HTTP {e.code} for {url}")
            raise SyncError(f"HTTP {e.code} for {url}")
        except (urllib.error.URLError, TimeoutError, OSError) as e:
            if attempt == attempts[-1]:
                decor_result(url, type(e).__name__ if isinstance(e, TimeoutError) else str(getattr(e, "reason", e)))
                raise SyncError(f"cannot reach {url}: {e}")


def effective_version(canonical):
    """'...--20250714064425' -> '2025-07-14T06:44:25' (the ART-DECOR effective date), or ''."""
    eff = split_decor(canonical)[1] or ""
    if not re.fullmatch(r"\d{14}", eff):
        return ""
    return f"{eff[0:4]}-{eff[4:6]}-{eff[6:8]}T{eff[8:10]}:{eff[10:12]}:{eff[12:14]}"


def resource_version(entry, r):
    if entry.get("decor_id"):  # a CodeSystem of the project: ART-DECOR writes its effective date as version
        return r.get("version", "")
    if entry["type"] != "ValueSet" and entry["source"] == "decor":
        return effective_version(r["url"])
    return r.get("version", "")


def split_decor(canonical):
    """'http://decor.../<Type>/<oid>[--<effective>]' -> (oid, effective or None)."""
    last = canonical.rstrip("/").split("/")[-1]
    oid, _, eff = last.partition("--")
    return oid, eff or None


def decor_ref(entry):
    """(oid, effective or None) of a lock entry from ART-DECOR: from its canonical, or for a CodeSystem of
    the project (whose canonical is its own) from decor_id and the pinned version."""
    if entry.get("decor_id"):
        return entry["decor_id"], re.sub(r"\D", "", entry.get("version") or "")[:14] or None
    return split_decor(entry["canonical"])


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
        oid, _ = decor_ref(entry)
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
        oid, eff = decor_ref(entry)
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
        oid, eff = decor_ref(entry)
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
    if entry.get("decor_id") and r.get("id") != entry["decor_id"]:
        r = dict(r, id=entry["decor_id"])  # ART-DECOR names several of them 'sct': the OID is unique
    OUT_DIR.mkdir(parents=True, exist_ok=True)
    f = out_file(entry)
    f.write_text(json.dumps(r, indent=2, ensure_ascii=False) + "\n", encoding="utf-8", newline="\n")
    return f


# ---------------------------------------------------------------------------
# FENIX CodeSystems (NZa, CIBG): committed in terminology/fenix/, made by the fenix repository
def fenix_files():
    return sorted(FENIX_DIR.glob("*/CodeSystem-*.json"))


def load_fenix():
    """The committed FENIX CodeSystems, as dicts."""
    return [json.loads(f.read_text(encoding="utf-8")) for f in fenix_files()]


def latest_fenix_run():
    runs = sorted(d for d in FENIX_OUTPUT.glob("*/conformance") if d.is_dir()) if FENIX_OUTPUT.exists() else []
    if not runs:
        raise SyncError(f"no FENIX output in {FENIX_OUTPUT}: run FENIX conformance first (see the docstring)")
    return runs[-1]


def lookup(entry, code):
    """CodeSystem/$lookup of one code on the entry's server.

    Returns dict(found, display, designations, inactive, message). Raises SyncError when the
    server cannot answer (unreachable, no sign-in, 5xx), so the code stays not validated."""
    params = {"system": entry["canonical"], "code": code}
    if entry.get("version"):
        params["version"] = entry["version"]
    url = f"{entry['base']}/CodeSystem/$lookup?" + urllib.parse.urlencode(params)
    try:
        body = fetch_json(url, entry)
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
    try:
        body = fetch_json(url, entry)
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
    try:
        return resolve_nts(url, rtype)
    except NotFound:
        row = decor_project_codesystems().get(plain) if rtype == "CodeSystem" else None
        if row is None:
            raise
    e = dict(type=rtype, source="decor", base=DECOR_BASE, canonical=plain, version="", decor_id=row["id"], mode="download")
    r = latest(e)[2]
    if r.get("resourceType") != "CodeSystem":
        raise NotFound(f"{plain}: ART-DECOR has no CodeSystem {row['id']}")
    e["version"] = resource_version(e, r)
    return e, r


DECOR_CS_LIST = CACHE_DIR / f"decor-codesystems-{DECOR_PROJECT.rstrip('-')}.json"
DECOR_MAX_AGE = datetime.timedelta(days=1)


def decor_cached_codesystems():
    """(rows as decor_project_codesystems gives them, the time of that copy) from terminology-cache/,
    whatever its age, without asking ART-DECOR; (None, None) when there is no copy."""
    try:
        cached = json.loads(DECOR_CS_LIST.read_text(encoding="utf-8"))
        when = datetime.datetime.fromtimestamp(DECOR_CS_LIST.stat().st_mtime)
    except (OSError, ValueError):
        return None, None
    return {r["url"]: r for r in cached.get("rows", [])}, when


def decor_project_codesystems(refresh=False):
    """{canonical: row} of the CodeSystems of the ART-DECOR project DECOR_PROJECT: its own (not those it
    refers to), the latest per canonical, without the cancelled, deprecated and rejected ones. The canonical
    is the code system's canonical URI, else urn:oid:<oid>, as ART-DECOR writes it in FHIR. A row: id (OID),
    name, status, effective, version, url. Kept for a day in terminology-cache/; when ART-DECOR cannot be
    reached the older copy is used, else SyncError."""
    cached = None
    if DECOR_CS_LIST.exists():
        cached = json.loads(DECOR_CS_LIST.read_text(encoding="utf-8"))
        age = datetime.datetime.now() - datetime.datetime.fromtimestamp(DECOR_CS_LIST.stat().st_mtime)
        if age < DECOR_MAX_AGE and not refresh:
            return {r["url"]: r for r in cached["rows"]}
    try:
        body = get_json(f"{DECOR_API}/codesystem?" + urllib.parse.urlencode({"prefix": DECOR_PROJECT}))
    except SyncError:
        if cached:
            return {r["url"]: r for r in cached["rows"]}
        raise
    latest_row = {}
    for c in body.get("codeSystem", []):
        oid = c.get("id")
        if not oid or c.get("ref") or c.get("statusCode") in DECOR_SKIP:
            continue
        row = dict(id=oid, name=c.get("displayName") or c.get("name") or oid, status=c.get("statusCode") or "",
                   effective=c.get("effectiveDate") or "", version=c.get("versionLabel") or "",
                   url=c.get("canonicalUri") or f"urn:oid:{oid}")
        if row["url"] not in latest_row or row["effective"] > latest_row[row["url"]]["effective"]:
            latest_row[row["url"]] = row
    rows = sorted(latest_row.values(), key=lambda r: r["name"].lower())
    CACHE_DIR.mkdir(parents=True, exist_ok=True)
    DECOR_CS_LIST.write_text(json.dumps(dict(project=DECOR_PROJECT, rows=rows), ensure_ascii=False, indent=1),
                             encoding="utf-8")
    return {r["url"]: r for r in rows}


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
    files = fenix_files()
    if files:  # the IG renders the complete FENIX CodeSystems from input/resources/
        OUT_DIR.mkdir(parents=True, exist_ok=True)
        for f in files:
            (OUT_DIR / f.name).write_bytes(f.read_bytes())
        print(f"  FENIX: {len(files)} CodeSystem(s) copied from {FENIX_DIR.relative_to(ROOT)} to {OUT_DIR.relative_to(ROOT)}")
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
    """(label, [CodeSystem]) for `show`: FENIX CodeSystems by id, id prefix or url, or a locked CodeSystem."""
    fenix = load_fenix()
    hits = [cs for cs in fenix if target in (cs.get("id"), cs.get("url")) or cs.get("id", "").startswith(target)]
    if hits:
        return "", hits
    lock = load_lock()
    e = lock.get(unversioned(target))
    if not e or e["type"] != "CodeSystem":
        known = sorted({re.sub(r"-\d+$", "", cs["id"]) for cs in fenix}) + [k for k, v in lock.items() if v["type"] == "CodeSystem"]
        raise SyncError(f"'{target}' is neither a FENIX nor a locked CodeSystem (known: {', '.join(known) or 'none'})")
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
    """List the codes of a FENIX or a locked CodeSystem, as the generator validates against them."""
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
    versions = {}
    for cs in load_fenix():
        versions.setdefault(f"{cs.get('publisher') or cs['id']}", set()).add(cs.get("version", "?"))
    for who, vs in sorted(versions.items()):
        print(f"  FENIX {who}: committed version {', '.join(sorted(vs))}; FENIX checks the source "
              f"(run FENIX load, then py -3 _syncDefinitions.py fenix)")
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


def cmd_fenix(args):
    """Replace terminology/fenix/<source>/ by the CodeSystems of a FENIX conformance run."""
    run = Path(args.folder) if args.folder else latest_fenix_run()
    if not run.is_dir():
        raise SyncError(f"{run} is not a folder")
    found = {src: sorted((run / src).glob("CodeSystem-*.json")) for src in FENIX_SOURCES}
    if not any(found.values()):
        raise SyncError(f"no CodeSystem-*.json under {run}/{{{','.join(FENIX_SOURCES)}}}")
    print(f"FENIX run: {run}")
    for src, files in found.items():
        if not files:
            print(f"  {src}: none in this run, kept as it is")
            continue
        for f in files:  # check before replacing anything
            cs = json.loads(f.read_text(encoding="utf-8"))
            if cs.get("resourceType") != "CodeSystem" or not cs.get("url") or cs.get("content") != "complete":
                raise SyncError(f"{f}: not a complete CodeSystem with a url")
        dest = FENIX_DIR / src
        old = {f.name: f.read_bytes() for f in dest.glob("CodeSystem-*.json")} if dest.exists() else {}
        dest.mkdir(parents=True, exist_ok=True)
        new = {f.name: f.read_bytes() for f in files}
        for name in set(old) - set(new):
            (dest / name).unlink()
        for name, data in new.items():
            (dest / name).write_bytes(data)
        changed = sum(1 for n in new if old.get(n) != new[n])
        versions = sorted({json.loads(d).get("version", "?") for d in new.values()})
        print(f"  {src}: {len(new)} CodeSystem(s), version {', '.join(versions)}; "
              f"{changed} changed, {len(set(old) - set(new))} removed")
    print("Now: py -3 _syncDefinitions.py fetch, py -3 _generateFromDefinitions.py, and commit terminology/fenix/")
    return 0


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)
    f = sub.add_parser("fetch")
    f.add_argument("--strict", action="store_true", help="exit 1 when a download fails")
    f.add_argument("--force", action="store_true", help="download again even when the pinned version is already present")
    sh = sub.add_parser("show", help="list the codes of a FENIX or a locked CodeSystem")
    sh.add_argument("target", help="FENIX CodeSystem id, id prefix or url (e.g. nza-zorgtype, nza-dbc-diagnose-0318) "
                                   "or the canonical of a locked CodeSystem")
    sh.add_argument("text", nargs="?", help="only codes whose code, display or system contains this text")
    sub.add_parser("check")
    fx = sub.add_parser("fenix", help="copy the CodeSystems of FENIX into terminology/fenix/")
    fx.add_argument("folder", nargs="?", help="a FENIX conformance folder (default: the latest ../fenix/output/<run>/conformance)")
    u = sub.add_parser("update")
    u.add_argument("canonical", nargs="*", help="only these locked definitions (default: all)")
    dp = sub.add_parser("decor-push", help="keep the CodeSystems and ValueSets of input/fsh/definitions/decor-push.yaml "
                                           "in the ART-DECOR project (without --apply: only show what would change)")
    dp.add_argument("--apply", action="store_true", help="write the changes to ART-DECOR (DECOR_USERNAME / DECOR_PASSWORD)")
    dp.add_argument("--force", action="store_true", help="also when more than half of the codes on ART-DECOR would be deprecated")
    dp.add_argument("--release", action="store_true", help="the ValueSets as final (a release of the IG; the workflow on a tag)")
    args = ap.parse_args()
    import _log
    _log.install()

    def cmd_decor_push(a):
        import _decorMirror  # imports the generator, which imports this module (as _syncDefinitions, not __main__)
        try:
            return _decorMirror.cmd_push(a)
        except _decorMirror.S.SyncError as e:  # that module's SyncError is another class than this script's
            raise SyncError(str(e))
    try:
        sys.exit({"fetch": cmd_fetch, "show": cmd_show, "check": cmd_check, "update": cmd_update, "fenix": cmd_fenix,
                  "decor-push": cmd_decor_push}[args.cmd](args))
    except SyncError as e:
        sys.exit(f"ERROR: {e}")


if __name__ == "__main__":
    main()
