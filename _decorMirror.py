#!/usr/bin/env python3
"""
_decorMirror.py

Keeps CodeSystems and ValueSets of this repository in the ART-DECOR project san-gen (S.DECOR_PROJECT), as
chosen in input/fsh/definitions/decor-push.yaml. This repository is the source; ART-DECOR holds a copy.

  py -3 _syncDefinitions.py decor-push                      what would change (nothing is written)
  py -3 _syncDefinitions.py decor-push --apply              write it to ART-DECOR
  py -3 _syncDefinitions.py decor-push --apply --release    idem, the ValueSets as final (the workflow on a tag)

CodeSystems (made in FSH, or from FENIX: NZa, CIBG), found on ART-DECOR by canonicalUri:
  create       not on ART-DECOR yet
  new version  CodeSystem.version differs from the versionLabel there: a new version (new effectiveDate);
               codes that are no longer here stay in it as deprecated
  patch        same version, other codes or texts: the changed codes are patched in place
  in sync      nothing to do
  A change that would deprecate more than half of the codes on ART-DECOR (e.g. another code format under
  the same canonical) is refused unless forced: it is almost always a mismatch, not an update.

ValueSets (made in FSH, except those per dataset in input/fsh/generated/), found by canonicalUri (or name):
  create       not on ART-DECOR yet
  new version  the IG version (sushi-config.yaml) differs from the versionLabel there
  update       same version, other contents, still draft: replaced in place
  in sync      nothing to do
  On ART-DECOR a ValueSet names a code system by its OID: urn:oid:<oid>, a CodeSystem of the project (so
  the CodeSystems go first), or the OID the FHIR packages give it (NamingSystem, CodeSystem.identifier).

Signing in: DECOR_USERNAME / DECOR_PASSWORD (.env, or repository secrets in CI), an account with edit
rights in the project. Standard library only.
"""

import datetime
import fnmatch
import json
import os
import re
import sys
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path

ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT))

import _syncDefinitions as S  # noqa: E402
import _terminology as T  # noqa: E402

CONFIG = ROOT / "input" / "fsh" / "definitions" / "decor-push.yaml"
SUSHI_CONFIG = ROOT / "sushi-config.yaml"
EDITABLE = {"new", "draft", "pending"}  # a final CodeSystem or ValueSet on ART-DECOR is not changed in place
GONE = {"deprecated", "retired", "cancelled", "rejected"}
MAX_DEPRECATE = 0.5                     # more than this share of the codes deprecated: refused unless forced
PATCH_BATCH = 200                       # operations per PATCH request
DECOR_VS = "http://decor.nictiz.nl/fhir/ValueSet/"
_TOKEN = {}


# ---------------------------------------------------------------------------
# The ART-DECOR API
# ---------------------------------------------------------------------------
def request(method, path, body=None, token=None, params=None, timeout=None):
    """A call to the ART-DECOR API as JSON. Raises S.SyncError with the server's own message, and at once
    while ART-DECOR counts as down (S.decor_check). A read waits S.TIMEOUT, a write longer (a large
    CodeSystem takes a while to store)."""
    url = f"{S.DECOR_API}{path}" + ("?" + urllib.parse.urlencode(params) if params else "")
    S.decor_check(url)
    timeout = timeout or (S.TIMEOUT if method == "GET" else 180)
    req = urllib.request.Request(url, method=method, data=None if body is None else json.dumps(body).encode("utf-8"),
                                 headers={"Accept": "application/json", "Content-Type": "application/json",
                                          "User-Agent": "sim-on-fhir-decor/1.0"})
    if token:  # the API documents X-Auth-Token; Authorization: Bearer is accepted too
        req.add_header("X-Auth-Token", token)
        req.add_header("Authorization", f"Bearer {token}")
    try:
        with urllib.request.urlopen(req, timeout=timeout) as r:
            raw = r.read().decode("utf-8")
        S.decor_result(url)
        return json.loads(raw) if raw.strip() else {}
    except urllib.error.HTTPError as e:
        S.decor_result(url, f"HTTP {e.code}" if e.code >= 500 else None)
        text = e.read().decode("utf-8", errors="replace")
        try:
            j = json.loads(text)
            text = j.get("description") or j.get("message") or j.get("error") or text
        except ValueError:
            pass
        raise S.SyncError(f"ART-DECOR {method} {path}: HTTP {e.code} {re.sub(r'<[^>]+>', ' ', str(text)).strip()[:400]}")
    except (urllib.error.URLError, TimeoutError, OSError) as e:
        S.decor_result(url, type(e).__name__ if isinstance(e, TimeoutError) else str(getattr(e, "reason", e)))
        raise S.SyncError(f"ART-DECOR is not reachable ({method} {path}): {e}")


def signed():
    return bool(os.environ.get("DECOR_USERNAME") and os.environ.get("DECOR_PASSWORD"))


def token(again=False):
    if again or "t" not in _TOKEN:
        if not signed():
            raise S.SyncError("DECOR_USERNAME and DECOR_PASSWORD are not set (.env, or repository secrets in CI): an "
                              f"ART-DECOR account with edit rights in the project {S.DECOR_PROJECT.rstrip('-')} is needed")
        r = request("POST", "/token", dict(username=os.environ["DECOR_USERNAME"], password=os.environ["DECOR_PASSWORD"]))
        if not r.get("token"):
            raise S.SyncError("ART-DECOR gave no token: check DECOR_USERNAME / DECOR_PASSWORD")
        _TOKEN["t"] = r["token"]
    return _TOKEN["t"]


def write(method, path, body, params=None):
    """A signed call; signs in again once when the token has expired."""
    try:
        return request(method, path, body, token(), params)
    except S.SyncError as e:
        if "HTTP 401" not in str(e):
            raise
        return request(method, path, body, token(again=True), params)


def cs_path(oid, effective):
    return f"/codesystem/{urllib.parse.quote(oid, safe='')}/{urllib.parse.quote(effective, safe='')}"


def vs_path(oid, effective):
    return f"/valueset/{urllib.parse.quote(oid, safe='')}/{urllib.parse.quote(effective, safe='')}"


def native(oid, effective):
    """A CodeSystem as ART-DECOR keeps it (not the FHIR rendering, never cached): (codeSystem, codedConcepts)."""
    cs = request("GET", cs_path(oid, effective))
    return cs, [c for cl in cs.get("conceptList") or [] for c in cl.get("codedConcept") or []]


def project_valuesets():
    """{canonicalUri or name: row} of the project's own ValueSets (not those it refers to), the latest
    version each. A row: id, name, effective, status, version, canonical."""
    body = request("GET", "/valueset", params={"prefix": S.DECOR_PROJECT})
    latest = {}
    for v in body.get("valueSet", []):
        if not v.get("id") or v.get("ref") or (v.get("ident") and v["ident"] != S.DECOR_PROJECT):
            continue
        row = dict(id=v["id"], name=v.get("name") or "", effective=v.get("effectiveDate") or "",
                   status=v.get("statusCode") or "", version=v.get("versionLabel") or "", canonical=v.get("canonicalUri") or "")
        if row["id"] not in latest or row["effective"] > latest[row["id"]]["effective"]:
            latest[row["id"]] = row
    out = {}
    for row in latest.values():
        if row["status"] in GONE:
            continue
        for k in filter(None, (row["canonical"], "name:" + row["name"])):
            if k not in out or row["effective"] > out[k]["effective"]:
                out[k] = row
    return out


# ---------------------------------------------------------------------------
# What this repository has: the configuration and what it names
# ---------------------------------------------------------------------------
def load_config(path=CONFIG):
    """{'codesystems': [...], 'valuesets': [...]} from decor-push.yaml."""
    out = {"codesystems": [], "valuesets": []}
    if not path.exists():
        return out
    cur = None
    for n, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        text = re.sub(r"\s+#.*$", "", line).rstrip()
        if not text.strip() or text.lstrip().startswith("#"):
            continue
        m_sec = re.fullmatch(r"(codesystems|valuesets):\s*", text)
        m_item = re.fullmatch(r"\s+-\s*(\S+)", text)
        if m_sec:
            cur = out[m_sec.group(1)]
        elif m_item and cur is not None:
            cur.append(m_item.group(1))
        else:
            raise S.SyncError(f"{path.name}:{n}: cannot read {line.strip()!r} "
                              f"(expected 'codesystems:' or 'valuesets:' and '  - <id>')")
    return out


def ig_version():
    """The IG version as versionLabel: from sushi-config.yaml, without the -snapshot-<sha> that _release.py
    stamps on a build that is not a release, so a draft is updated in place until the release of that
    version (whose tag stamps the plain version) makes it final."""
    m = re.search(r"^version:\s*['\"]?([^'\"\s#]+)", SUSHI_CONFIG.read_text(encoding="utf-8"), re.M)
    if not m:
        raise S.SyncError(f"{SUSHI_CONFIG.name} has no version")
    return re.sub(r"-snapshot-[0-9a-f]+$", "", m.group(1))


def selected_codesystems(defs, fenix=None, entries=None):
    """[(origin, CodeSystem)] named by the configuration; origin is 'FSH' or 'FENIX'. An entry that matches
    nothing is an error: a typo should not silently keep a CodeSystem off ART-DECOR."""
    entries = load_config()["codesystems"] if entries is None else entries
    fsh = [cs for cs in defs["cs"].values() if cs.get("url") and cs.get("content", "complete") == "complete"]
    fenix = S.load_fenix() if fenix is None else fenix
    out, seen = [], set()
    for e in entries:
        if e == "fsh:*":
            hits = [("FSH", cs) for cs in fsh]
        else:
            hits = [("FSH", cs) for cs in fsh if fnmatch.fnmatchcase(cs["id"], e)]
            hits += [("FENIX", cs) for cs in fenix if fnmatch.fnmatchcase(cs["id"], e)]
            if not hits:
                raise S.SyncError(f"{CONFIG.name}: no CodeSystem in FSH or FENIX has the id {e}")
        for origin, cs in hits:
            if cs["url"] not in seen:
                seen.add(cs["url"])
                out.append((origin, cs))
    return out


def selected_valuesets(defs, entries=None):
    """[ValueSet] named by the configuration (made in FSH; fsh:* without those per dataset in generated/)."""
    entries = load_config()["valuesets"] if entries is None else entries
    own = []
    for vs_id, vs in sorted(defs["vs"].items()):
        loc = (defs["loc"].get(("vs", vs_id)) or [""])[0] or ""
        if vs.get("url"):
            own.append((vs_id, vs, loc.replace("\\", "/").startswith("generated/")))
    out, seen = [], set()
    for e in entries:
        hits = [vs for vs_id, vs, per_dataset in own if not per_dataset] if e == "fsh:*" else \
               [vs for vs_id, vs, _ in own if fnmatch.fnmatchcase(vs_id, e)]
        if not hits and e != "fsh:*":
            raise S.SyncError(f"{CONFIG.name}: no ValueSet in FSH has the id {e}")
        for vs in hits:
            if vs["url"] not in seen:
                seen.add(vs["url"])
                out.append(vs)
    return out


# ---------------------------------------------------------------------------
# CodeSystems
# ---------------------------------------------------------------------------
def _decor_date(value):
    """'2018-03-01' or a FHIR dateTime -> '2018-03-01T00:00:00' as ART-DECOR writes it, else None."""
    m = re.match(r"(\d{4}-\d{2}-\d{2})(T\d{2}:\d{2}:\d{2})?", str(value or ""))
    return (m.group(1) + (m.group(2) or "T00:00:00")) if m else None


def concepts_of(cs):
    """The codedConcepts for a FHIR CodeSystem, in its order; a nested concept gets its depth as level."""
    lang = cs.get("language") or "nl-NL"
    out = []

    def walk(concepts, level):
        for c in concepts:
            status = str(T._prop(c, "status") or "").lower()
            kids = c.get("concept") or []
            d = {"code": c["code"],
                 "statusCode": "retired" if status in ("retired", "inactive") else "deprecated" if status == "deprecated" else "active",
                 "level": str(level), "type": "S" if kids else "L",
                 "designation": [{"language": lang, "type": "preferred", "displayName": c.get("display") or c["code"]}]}
            start = _decor_date(T._prop(c, "effectiveDate"))
            end = _decor_date(T._prop(c, "retirementDate") or T._prop(c, "expirationDate"))
            if start:
                d["effectiveDate"] = start
            if end:
                d["expirationDate"] = end
            if c.get("definition"):
                d["desc"] = [{"language": lang, "#text": c["definition"]}]
            out.append(d)
            walk(kids, level + 1)

    walk(cs.get("concept", []), 0)
    return out


def _fingerprint(c):
    """What is compared between here and ART-DECOR for one code."""
    name = next((d.get("displayName") or d.get("#text") for d in c.get("designation") or []), "")
    desc = next((d.get("#text") for d in c.get("desc") or []), "")
    return (c.get("statusCode") or "", (name or "").strip(), re.sub(r"\s+", " ", re.sub(r"<[^>]+>", " ", desc or "")).strip(),
            str(c.get("level") or "0"), c.get("type") or "L", (c.get("effectiveDate") or "")[:10], (c.get("expirationDate") or "")[:10])


def plan_codesystems(defs, force=False, rows=None):
    """Per selected CodeSystem what decor-push would do. Asks ART-DECOR (read only)."""
    rows = S.decor_project_codesystems(refresh=True) if rows is None else rows
    out = []
    for origin, cs in selected_codesystems(defs):
        want = concepts_of(cs)
        p = dict(kind="CodeSystem", url=cs["url"], id=cs["id"], title=cs.get("title") or cs.get("name") or cs["id"],
                 origin=origin, version=cs.get("version") or "", codes=len(want), target=None, action="", problem="",
                 add=0, change=0, deprecate=0)
        row = rows.get(cs["url"])
        if row is None:
            p.update(action="create", add=len(want))
            out.append(p)
            continue
        have_cs, have = native(row["id"], row["effective"])
        p["target"] = dict(oid=row["id"], effective=row["effective"], name=row["name"],
                           status=have_cs.get("statusCode") or row["status"], version=have_cs.get("versionLabel") or "")
        have_by = {c.get("code"): c for c in have if c.get("code")}
        want_by = {c["code"]: c for c in want}
        p["add"] = sum(1 for k in want_by if k not in have_by)
        p["change"] = sum(1 for k, c in want_by.items() if k in have_by and _fingerprint(c) != _fingerprint(have_by[k]))
        p["deprecate"] = sum(1 for k, c in have_by.items() if k not in want_by and c.get("statusCode") not in GONE)
        if p["target"]["version"] != p["version"]:
            p["action"] = "new version"
        elif p["add"] or p["change"] or p["deprecate"]:
            p["action"] = "patch"
        else:
            p["action"] = "in sync"
        if p["action"] == "patch" and p["target"]["status"] not in EDITABLE:
            p["problem"] = (f"status {p['target']['status']} on ART-DECOR: not changed in place; give the CodeSystem "
                            f"here a new version to make a new version there")
        if have_by and p["deprecate"] > MAX_DEPRECATE * len(have_by) and not force:
            p["problem"] = (f"{p['deprecate']} of the {len(have_by)} codes on ART-DECOR are not here (e.g. "
                            f"{', '.join(list(k for k in have_by if k not in want_by)[:3])}; here e.g. "
                            f"{', '.join(list(want_by)[:3])}): another code format under the same canonical? "
                            f"Refused; force it only when the codes here are the right ones")
        out.append(p)
    return out


def _cs_header(cs, now):
    lang = cs.get("language") or "nl-NL"
    h = {"name": re.sub(r"[^A-Za-z0-9_-]+", "_", cs.get("name") or cs["id"]).strip("_") or cs["id"],
         "displayName": cs.get("title") or cs.get("name") or cs["id"], "statusCode": "draft",
         "canonicalUri": cs["url"], "caseSensitive": "true" if cs.get("caseSensitive", True) else "false"}
    if cs.get("version"):
        h["versionLabel"] = cs["version"]
    h["desc"] = [{"language": lang, "lastTranslated": now,
                  "#text": (cs.get("description") or h["displayName"]) +
                           f" Kopie van {cs['url']} uit de repository sim-on-fhir ({cs['id']}); wijzigingen worden daar gemaakt."}]
    return h


def _merged(cs, have):
    """The concepts of a new version: those here, then those only on ART-DECOR as deprecated."""
    want = concepts_of(cs)
    codes = {c["code"] for c in want}
    for c in have:
        if c.get("code") and c["code"] not in codes:
            old = {k: v for k, v in c.items() if k in ("code", "designation", "desc", "effectiveDate", "expirationDate")}
            old.update(statusCode=c["statusCode"] if c.get("statusCode") in ("retired", "cancelled", "rejected") else "deprecated",
                       level="0", type="L")
            want.append(old)
    return want


def _patch_codesystem(cs, target):
    _, have = native(target["oid"], target["effective"])
    have_by = {c.get("code"): c for c in have if c.get("code")}
    want = concepts_of(cs)
    want_codes = {c["code"] for c in want}
    ops = []
    for c in want:
        old = have_by.get(c["code"])
        if old is None:
            ops.append({"op": "add", "path": f"/conceptList/codedConcept/{c['code']}", "value": {"codedConcept": c}})
        elif _fingerprint(c) != _fingerprint(old):
            ops.append({"op": "replace", "path": f"/conceptList/codedConcept/{c['code']}", "value": {"codedConcept": c}})
    for code, c in have_by.items():
        if code not in want_codes and c.get("statusCode") not in GONE:
            ops.append({"op": "replace", "path": f"/conceptList/codedConcept/{code}",
                        "value": {"codedConcept": dict(c, statusCode="deprecated")}})
    path = cs_path(target["oid"], target["effective"])
    for i in range(0, len(ops), PATCH_BATCH):
        write("PATCH", path, {"parameter": ops[i:i + PATCH_BATCH]})
    _, after = native(target["oid"], target["effective"])
    after_codes = {c.get("code") for c in after}
    missing = [c["code"] for c in want if c["code"] not in after_codes]
    if missing:
        raise S.SyncError(f"ART-DECOR accepted the patch, but lacks {len(missing)} code(s), e.g. {', '.join(missing[:5])}")
    return f"patched {len(ops)} code(s) in {target['oid']}"


def _apply_codesystem(p, cs, now):
    if p["action"] == "create":
        r = write("POST", "/codesystem", dict(_cs_header(cs, now), conceptList=[{"codedConcept": concepts_of(cs)}]),
                  params={"prefix": S.DECOR_PROJECT})
        return f"created {r.get('id', '?')} ({r.get('effectiveDate', '?')})"
    if p["action"] == "new version":
        t = p["target"]
        _, have = native(t["oid"], t["effective"])
        r = write("POST", "/codesystem", dict(_cs_header(cs, now), id=t["oid"], conceptList=[{"codedConcept": _merged(cs, have)}]),
                  params={"prefix": S.DECOR_PROJECT})
        return f"new version {r.get('effectiveDate', '?')} of {t['oid']}"
    return _patch_codesystem(cs, p["target"])


# ---------------------------------------------------------------------------
# ValueSets
# ---------------------------------------------------------------------------
def package_oids(package_dirs):
    """{canonical: OID} from the FHIR packages: NamingSystem (uri + oid) and CodeSystem.identifier urn:oid."""
    out = {}
    for d in package_dirs:
        try:
            index = json.loads((Path(d) / ".index.json").read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        for f in index.get("files", []):
            if f.get("resourceType") not in ("NamingSystem", "CodeSystem"):
                continue
            try:
                r = json.loads((Path(d) / f["filename"]).read_text(encoding="utf-8"))
            except (OSError, ValueError):
                continue
            if r["resourceType"] == "NamingSystem":  # every uri of it (old ones too) -> its (preferred) OID
                oids = sorted((not u.get("preferred", True), u["value"]) for u in r.get("uniqueId", [])
                              if u.get("type") == "oid" and u.get("value"))
                if oids:
                    for u in r.get("uniqueId", []):
                        if u.get("type") == "uri" and u.get("value"):
                            out.setdefault(u["value"], oids[0][1])
            else:
                for i in r.get("identifier", []):
                    v = str(i.get("value") or "")
                    if v.startswith("urn:oid:") and r.get("url"):
                        out.setdefault(r["url"], v[8:])
    return out


class Oids:
    """The OID of a code system for a ValueSet on ART-DECOR."""

    PENDING = "(OID after creating it)"

    def __init__(self, rows, package_dirs, pending=()):
        self.rows, self.pkg_dirs, self.pending, self._pkg = rows, package_dirs, set(pending), None

    def __call__(self, system):
        if system.startswith("urn:oid:"):
            return system[8:]
        if system in self.rows:  # a CodeSystem of the project (also those pushed from here)
            return self.rows[system]["id"]
        if system in self.pending:  # created by this run before the ValueSets
            return self.PENDING
        if self._pkg is None:
            self._pkg = package_oids(self.pkg_dirs)
        return self._pkg.get(system)


def vs_items(vs, oid, display, own_vs):
    """The ART-DECOR items of a FHIR ValueSet, and the problems that keep it off ART-DECOR. oid(system) and
    display(system, code) look things up; own_vs(canonical) is the OID of a ValueSet of the project."""
    items, problems = [], []

    def system_oid(system):
        o = oid(system)
        if not o:
            problems.append(f"no OID known for code system {system} (not urn:oid, not in the project, not in the FHIR packages)")
        return o

    for part in ("include", "exclude"):
        for inc in vs.get("compose", {}).get(part, []):
            for ref in inc.get("valueSet", []):
                plain = ref.split("|")[0]
                o = plain[len(DECOR_VS):].split("--")[0] if plain.startswith(DECOR_VS) else own_vs(plain)
                if o:
                    items.append({"is": part, "ref": o})
                else:
                    problems.append(f"{part}s ValueSet {plain}, which is not on ART-DECOR (push it first)")
            system = inc.get("system")
            if not system:
                continue
            o = system_oid(system)
            if not o:
                continue
            for f in inc.get("filter", []):
                if f.get("property") == "concept" and f.get("op") in ("is-a", "descendent-of", "is-not-a"):
                    items.append({"is": part, "op": f["op"], "code": f["value"], "codeSystem": o,
                                  "displayName": display(system, f["value"]) or f["value"]})
                else:
                    problems.append(f"filter {f.get('property')} {f.get('op')} {f.get('value')} on {system}: ART-DECOR has no such operator")
            concepts = inc.get("concept", [])
            if concepts and part == "exclude":
                problems.append(f"excludes single codes of {system}: ART-DECOR excludes only with an operator (is-a)")
            elif concepts:
                for c in concepts:
                    items.append({"is": "concept", "code": c["code"], "codeSystem": o,
                                  "displayName": c.get("display") or display(system, c["code"]) or c["code"],
                                  "level": "0", "type": "L"})
            if part == "include" and not concepts and not inc.get("filter"):
                items.append({"is": "completeCodeSystem", "codeSystem": o})
    return items, list(dict.fromkeys(problems))


def _items_key(items):
    """What is compared between here and ART-DECOR: the items without their order and generated parts."""
    keys = set()
    for i in items or []:
        keys.add((i.get("is"), i.get("ref") or "", i.get("op") or "", str(i.get("code") or ""), i.get("codeSystem") or "",
                  (i.get("displayName") or "").strip() if i.get("is") == "concept" else ""))
    return keys


def plan_valuesets(defs, display, package_dirs, release=False, rows=None, vsrows=None, pending=()):
    """Per selected ValueSet what decor-push would do. Asks ART-DECOR (read only). pending: canonicals of
    CodeSystems this run creates first (their OID is not known yet)."""
    rows = S.decor_project_codesystems() if rows is None else rows
    vsrows = project_valuesets() if vsrows is None else vsrows
    oid = Oids(rows, package_dirs, pending)
    version = ig_version()
    status = "final" if release else "draft"
    out = []
    for vs in selected_valuesets(defs):
        target = vsrows.get(vs["url"]) or vsrows.get("name:" + (vs.get("name") or ""))
        items, problems = vs_items(vs, oid, display, lambda c: (vsrows.get(c) or {}).get("id"))
        p = dict(kind="ValueSet", url=vs["url"], id=vs["id"], title=vs.get("title") or vs.get("name") or vs["id"],
                 origin="FSH", version=version, codes=sum(1 for i in items if i["is"] == "concept"), items=items,
                 status=status, target=None, action="", problem="; ".join(problems), add=0, change=0, deprecate=0)
        if target is None:
            p.update(action="create", add=len(items))
            out.append(p)
            continue
        have = request("GET", vs_path(target["id"], target["effective"]))
        p["target"] = dict(oid=target["id"], effective=target["effective"], name=target["name"],
                           status=have.get("statusCode") or target["status"], version=have.get("versionLabel") or "")
        want_k, have_k = _items_key(items), _items_key(have.get("items"))
        p["add"], p["deprecate"] = len(want_k - have_k), len(have_k - want_k)
        if p["target"]["version"] != version:
            p["action"] = "new version"
        elif want_k != have_k or (release and p["target"]["status"] != "final"):
            p["action"] = "update"
            if p["target"]["status"] not in EDITABLE:
                p["problem"] = p["problem"] or (f"status {p['target']['status']} on ART-DECOR with the same version {version}: "
                                                f"give the IG a new version to make a new version there")
        else:
            p["action"] = "in sync"
        out.append(p)
    return out


def _vs_body(vs, p, now):
    lang = vs.get("language") or "nl-NL"
    return {"name": re.sub(r"[^A-Za-z0-9_-]+", "_", vs.get("name") or vs["id"]).strip("_") or vs["id"],
            "displayName": vs.get("title") or vs.get("name") or vs["id"], "statusCode": p["status"],
            "canonicalUri": vs["url"], "versionLabel": p["version"],
            "desc": [{"language": lang, "lastTranslated": now,
                      "#text": (vs.get("description") or vs.get("title") or vs["id"]) +
                               f" Kopie van {vs['url']} uit de IG sim-on-fhir, versie {p['version']}; wijzigingen worden daar gemaakt."}],
            "items": p["items"]}


def _apply_valueset(p, vs, now):
    body = _vs_body(vs, p, now)
    if p["action"] == "create":
        r = write("POST", "/valueset", body, params={"prefix": S.DECOR_PROJECT})
        return f"created {r.get('id', '?')} ({r.get('effectiveDate', '?')}, {p['status']})"
    t = p["target"]
    if p["action"] == "new version":
        r = write("POST", "/valueset", dict(body, id=t["oid"]), params={"prefix": S.DECOR_PROJECT})
        return f"new version {r.get('effectiveDate', '?')} of {t['oid']} ({p['status']})"
    write("PUT", vs_path(t["oid"], t["effective"]), dict(body, id=t["oid"], effectiveDate=t["effective"]))
    return f"updated {t['oid']} ({t['effective']}, {p['status']})"


# ---------------------------------------------------------------------------
# The whole run
# ---------------------------------------------------------------------------
def plan(defs, display, package_dirs, force=False, release=False):
    rows = S.decor_project_codesystems(refresh=True)
    steps = plan_codesystems(defs, force, rows)
    pending = {p["url"] for p in steps if p["action"] == "create" and not p["problem"]}
    steps += plan_valuesets(defs, display, package_dirs, release, rows, project_valuesets(), pending)
    return steps


def apply(defs, display, package_dirs, force=False, release=False, log=print):
    """Carry out the plan: the CodeSystems, then (with the project's list of them again) the ValueSets.
    Returns the steps with per step 'done' or 'error'."""
    now = datetime.datetime.now().isoformat(timespec="seconds")
    by_url = {cs["url"]: cs for _, cs in selected_codesystems(defs)} | {vs["url"]: vs for vs in selected_valuesets(defs)}

    def run(steps, fn):
        for p in steps:
            if p["action"] == "in sync":
                continue
            if p["problem"]:
                p["error"] = p["problem"]
                log(f"  {p['kind']} {p['id']}: skipped, {p['problem']}")
                continue
            try:
                p["done"] = fn(p, by_url[p["url"]], now)
                log(f"  {p['kind']} {p['id']}: {p['done']}")
            except S.SyncError as e:
                p["error"] = str(e)
                log(f"  {p['kind']} {p['id']}: FAILED {e}")

    steps = plan_codesystems(defs, force)
    run(steps, _apply_codesystem)
    rows = S.decor_project_codesystems(refresh=True)  # with the CodeSystems just made: their OIDs
    vsteps = plan_valuesets(defs, display, package_dirs, release, rows, project_valuesets())
    run(vsteps, _apply_valueset)
    return steps + vsteps


def report(steps):
    for p in steps:
        t = p["target"]
        where = f"{t['oid']} {t['effective']} ({t['version'] or 'no version'}, {t['status']})" if t else "not on ART-DECOR"
        print(f"  {p['action']:<12} {p['kind']} {p['id']} [{p['origin']}, {p['version'] or 'no version'}, {p['codes']} codes] -> {where}")
        if p["action"] not in ("in sync", "create"):
            print(f"               {p['add']} new, {p['change']} changed, {p['deprecate']} "
                  + ("to deprecate" if p["kind"] == "CodeSystem" else "no longer in it"))
        if p["problem"]:
            print(f"               PROBLEM: {p['problem']}")
        if p.get("done"):
            print(f"               done: {p['done']}")


def cmd_push(args):
    import _codeUI as U  # the definitions and displays as the page has them
    ws = U.WS.fresh()

    def display(system, code):
        return U._display(ws, system, code, lookup=True)
    print(f"ART-DECOR project {S.DECOR_PROJECT.rstrip('-')}, {CONFIG.name}, IG version {ig_version()}"
          + (", release (ValueSets final)" if args.release else ""))
    if not args.apply:
        steps = plan(ws.defs, display, ws.pkgs, args.force, args.release)
        print("What decor-push --apply would do:")
        report(steps)
        ws.save()
        return 1 if any(p["problem"] for p in steps) else 0
    steps = apply(ws.defs, display, ws.pkgs, args.force, args.release)
    ws.save()
    report(steps)
    return 1 if any(p.get("error") for p in steps) else 0
