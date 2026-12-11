#!/usr/bin/env python3
"""
_codeUI.py

A local web page to find a code, check it against the definitions and add it to the FSH.

  py -3 _codeUI.py            start on http://127.0.0.1:8765 and open the browser
  py -3 _codeUI.py --port 9000 --no-browser

What it does
  search    type text ("crohn") and get codes: SNOMED CT, LOINC and ICD-10 from the NTS
            (ValueSet/$expand with a filter, Dutch where the NTS has it), the NZa and CIBG
            code systems from FENIX (terminology/fenix/) and the CodeSystems of this repository
            and of the ART-DECOR project san-gen (downloaded once per version)
  hierarchy for SNOMED CT: the parents and children of a concept (ECL >! and <! on the NTS)
  check     for one code and the element it is meant for (e.g. Condition.code):
              - does it exist in its code system, with which display (a code system that no other
                source has is taken from the ART-DECOR project san-gen);
              - is it within the required binding of the element (the same check as the
                generator: SAN profile, else nl-core / FHIR R4);
              - where is it used already: ValueSets (hand-written and generated), filters of
                data requirements, ObservationDefinitions
  add       write it into the FSH: a filter of a data requirement (code or code:below), a
            hand-written ValueSet, a new ObservationDefinition or a new data requirement; the
            answers of a coded one come from one list: the ValueSets of this repository and
            of the ART-DECOR project san-gen (with the zibs it refers to), or another way
  new code  a code that a CodeSystem of the ART-DECOR project san-gen does not have yet: added on
            ART-DECOR itself (a JSON patch, signed in with DECOR_USERNAME / DECOR_PASSWORD from .env),
            then the local copies of that CodeSystem are downloaded again and the code is picked
  ART-DECOR the CodeSystems and ValueSets of input/fsh/definitions/decor-push.yaml kept in the
            ART-DECOR project: first what would change, then apply (_decorMirror.py, also decor-push)
  generate  run _generateFromDefinitions.py --no-input and show its output, and per dataset
            the Group as FHIR JSON and the export query

The definitions are compiled with SUSHI once and again only after a FSH file changed (the
compile cache of the generator). The NTS needs NTS_USERNAME / NTS_PASSWORD (.env). The server
listens on 127.0.0.1 only; requests that write need the token of the page.

Standard library only.
"""

import argparse
import datetime
import json
import os
import re
import secrets
import subprocess
import sys
import threading
import urllib.parse
import webbrowser
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT))

import _generateFromDefinitions as G  # noqa: E402
import _syncDefinitions as S  # noqa: E402
import _terminology as T  # noqa: E402
import _decorMirror as M  # noqa: E402

PAGE = ROOT / "codeui" / "index.html"
TOKEN = secrets.token_urlsafe(24)
ANSI = re.compile(r"\x1b\[[0-9;]*m")

# Code systems searched on the NTS: label, system, the implicit value set that holds all its codes
NTS_SYSTEMS = [
    ("SNOMED CT", "http://snomed.info/sct", "http://snomed.info/sct?fhir_vs"),
    ("LOINC", "http://loinc.org", "http://loinc.org/vs"),
    ("ICD-10", "http://hl7.org/fhir/sid/icd-10-nl", "http://hl7.org/fhir/sid/icd-10-nl/vs"),  # CodeSystem.valueSet on the NTS
]
SNOMED = "http://snomed.info/sct"
SYSTEM_NAMES = {s: l for l, s, _ in NTS_SYSTEMS} | {"http://unitsofmeasure.org": "UCUM"}


def system_label(ws, system):
    """A short name of a code system for the page: SNOMED CT, the title of a FENIX or FSH CodeSystem, else
    the last part of its URL."""
    if system in SYSTEM_NAMES:
        return SYSTEM_NAMES[system]
    names = getattr(ws, "_system_names", None)
    if names is None:
        names = ws._system_names = {cs["url"]: cs.get("title") or cs.get("name") or cs["id"]
                                    for cs in ws.fenix + list(ws.defs["cs"].values()) if cs.get("url")}
        for url, r in ws.decor().items():
            names.setdefault(url, r["name"])
    return names.get(system) or (system or "").rstrip("/").rsplit("/", 1)[-1].rsplit(":", 1)[-1]


def _labelled(ws, rows):
    for r in rows:
        r["slabel"] = system_label(ws, r.get("system"))
    return rows


class UIError(Exception):
    pass


class DecorList:
    """The list of the ART-DECOR project's CodeSystems for the page. The copy in terminology-cache/ is used
    at once, whatever its age; when it is a day old or missing it is refreshed in a background thread, and
    while ART-DECOR is down that thread tries again after S.DECOR_RETRY_AFTER seconds (for at most
    RETRIES times). Nothing here waits for ART-DECOR or holds the lock of the workspace while asking it."""
    RETRIES = 30

    def __init__(self):
        self.lock, self.thread, self.error = threading.Lock(), None, None

    def rows(self):
        rows, when = S.decor_cached_codesystems()
        if rows is None or datetime.datetime.now() - when >= S.DECOR_MAX_AGE:
            self.refresh()
        return rows or {}

    def refresh(self):
        with self.lock:
            if not (self.thread and self.thread.is_alive()):
                self.thread = threading.Thread(target=self._run, name="decor-list", daemon=True)
                self.thread.start()

    def _run(self):
        for _ in range(self.RETRIES):
            _, before = S.decor_cached_codesystems()
            try:
                S.decor_project_codesystems(refresh=True)  # falls back to the old copy when ART-DECOR is down
                _, after = S.decor_cached_codesystems()
                ok = after is not None and after != before
            except S.SyncError as e:
                ok, self.error = False, str(e)
            if ok:
                self.error = None
                WS.decor_changed()
                return
            self.error = S.decor_unreachable() or self.error or "ART-DECOR did not answer"
            threading.Event().wait(S.DECOR_RETRY_AFTER + 1)

    def state(self):
        """For the header: state ok | stale | loading | unreachable | none, the date of the copy, the error."""
        rows, when = S.decor_cached_codesystems()
        busy = bool(self.thread and self.thread.is_alive())
        if self.error:
            state = "unreachable"
        elif rows is None:
            state = "loading" if busy else "none"
        elif datetime.datetime.now() - when < S.DECOR_MAX_AGE:
            state = "ok"
        else:
            state = "loading" if busy else "stale"
        return dict(state=state, date=when.isoformat(timespec="minutes") if when else None, error=self.error)


DECOR_CODESYSTEMS = DecorList()


# ---------------------------------------------------------------------------
# The definitions, compiled once per FSH state
# ---------------------------------------------------------------------------
class Workspace:
    def __init__(self):
        self.key, self.lock = None, threading.RLock()

    def fresh(self):
        """The workspace for the current FSH: compiled again (or from the cache) after a change."""
        with self.lock:
            key = G.fsh_hash()
            if key != self.key:
                self._load()
                self.key = key
            return self

    def _load(self):
        compiled, _ = G.compile_definitions()
        self.defs = G.load(compiled)
        self.pkgs = G.fhir_package_dirs()
        self.reg = S.Registry()
        self.res = G.Resolver(self.defs, self.reg, self.pkgs)
        self.totals = G.total_elements(self.defs, G.load_binding_config(), self.res.canonical)
        local = list(self.defs["vs"].values()) + [G.observation_codes_vs(self.defs, self.res.canonical)]
        self.vsets = T.ValueSets(local, self.pkgs, self.reg, S.CACHE_DIR / G.VALIDATE_CODE_CACHE)
        self.bounds = G.Bounds(self.defs, self.vsets, self.pkgs, self.totals)
        self.fenix = S.load_fenix()
        self.sources = {}
        self.aliases = G.fsh_aliases()
        self._decor, self._decor_cs = None, {}

    def decor(self):
        """{url: row} of the ART-DECOR CodeSystems that no other source has (this repository, FENIX, NTS),
        from the copy of the list (DECOR_CODESYSTEMS: never waits for ART-DECOR)."""
        with self.lock:
            if self._decor is None:
                covered = {s for _, s, _ in NTS_SYSTEMS} | {cs.get("url") for cs in self.fenix}
                covered |= {cs.get("url") for cs in self.defs["cs"].values()}
                self._decor = {url: r for url, r in DECOR_CODESYSTEMS.rows().items() if url not in covered}
            return self._decor

    def decor_changed(self):
        """The list of the project has been refreshed: compute what depends on it again."""
        with self.lock:
            if self.key is not None:
                self._decor = None
                self.__dict__.pop("_system_names", None)

    def decor_cs(self, system):
        """The CodeSystem resource of an ART-DECOR row (downloaded once per version), or None. A download
        happens outside the lock, so other requests go on meanwhile."""
        row = self.decor().get(system)
        if row is None:
            return None
        with self.lock:
            hit = self._decor_cs.get(system)
        if hit is None:
            hit = decor_codesystem(row)
            with self.lock:
                self._decor_cs[system] = hit
        return hit

    def source(self, system):
        """The validation source of one code system, as the generator builds it (or None): a CodeSystem of
        the ART-DECOR project that no other source has included (pinned in terminology-lock.json)."""
        if system not in self.sources:
            got = T.load_sources(S.CACHE_DIR, S.lookup, self.defs["cs"].values(), False, self.pkgs, {system},
                                 lambda s: self.reg.get(s, "CodeSystem"), self.reg.resource, self.fenix)
            self.sources.update(got)
            self.sources.setdefault(system, None)
        return self.sources[system]

    def save(self):
        T.save_sources({k: v for k, v in self.sources.items() if v})
        self.vsets.save()
        self.reg.save()


WS = Workspace()


# ---------------------------------------------------------------------------
# Meta: what the page offers in its lists
# ---------------------------------------------------------------------------
def coded_elements():
    """[(resource type, element, [token search parameters on it])] of the resources with a profile."""
    G._core_search_params()
    out = []
    for rt, spec in G.RESOURCES.items():
        for el in spec["elements"]:
            params = sorted(c for (b, c), t in G._SEARCH_PARAM_TYPES.items()
                            if b == rt and t == "token" and G._element(rt, c) == el)
            if params and G.core_element_types(rt, el) & G.CODED_TYPES:
                out.append((rt, el, params))
    return out


def _element_of(resource, param):
    """'Condition.code' for a token parameter (also chained: condition:Condition.code), else None."""
    t = G.token_target(resource, param)
    return f"{t['rt']}.{t['path']}" if t else None


def meta():
    ws = WS.fresh()
    d = ws.defs
    reqs = []
    for rid, r in sorted(d["req"].items()):
        crits = [dict(index=i, resource=c["resource"],
                      params=[dict(name=p["name"], element=_element_of(c["resource"], p["name"]))
                              for p in c.get("param", [])])
                 for i, c in enumerate(r.get("criteria", []))]
        reqs.append(dict(id=rid, title=r.get("title") or rid, folder=G.owner(d, "req", rid) or "",
                         file=(d["loc"].get(("req", rid)) or [None])[0], criteria=crits))
    vss = []
    for vs_id, vs in sorted(d["vs"].items()):
        loc = d["loc"].get(("vs", vs_id)) or (None,)
        vss.append(dict(id=vs_id, title=vs.get("title") or vs.get("name") or vs_id, url=vs.get("url"),
                        file=loc[0], editable=G.editable_vs(d, ws.res, vs.get("url", "")) == ("vs", vs_id)))
    systems = [dict(label=l, system=s, where="NTS") for l, s, _ in NTS_SYSTEMS]
    systems += [dict(label=cs.get("title") or cs["id"], system=cs["url"], where="FENIX") for cs in ws.fenix]
    systems += [dict(label=cs.get("title") or cs["id"], system=cs["url"], where="FSH")
                for cs in d["cs"].values() if cs.get("content", "complete") == "complete"]
    systems += [dict(label=r["name"], system=url, where="ART-DECOR") for url, r in ws.decor().items()]
    return dict(
        datasets=[dict(id=i, title=x.get("title") or i, group=x.get("group"), requirements=x.get("requirement", []))
                  for i, x in sorted(d["dataset"].items())],
        resources=sorted(G.RESOURCES), group_resources=group_resources(ws),
        requirements=reqs, valuesets=vss, systems=systems, sources=sources(ws),
        elements=[dict(rt=rt, el=el, params=ps) for rt, el, ps in coded_elements()],
        units=units_in_use(ws), ucum_sources=UCUM_SOURCES,
        nts=bool(os.environ.get("NTS_USERNAME")), decor=DECOR_CODESYSTEMS.state(), token=TOKEN)


# ---------------------------------------------------------------------------
# Search and hierarchy
# ---------------------------------------------------------------------------
def nts_expand(vs_url, text=None, count=50):
    params = {"url": vs_url, "count": str(count), "displayLanguage": "nl", "includeDesignations": "true"}
    if text:
        params["filter"] = text
    url = f"{S.NTS_BASE}/ValueSet/$expand?" + urllib.parse.urlencode(params)
    try:
        body = S.get_json(url, dict(source="nts"))  # signs in again when the token has expired
    except S.SyncError as e:
        raise UIError(f"NTS: {e}")
    out = []
    for c in body.get("expansion", {}).get("contains", []):
        syn = []
        for x in c.get("designation", []):
            v = x.get("value")
            if v and v != c.get("display") and v not in syn:
                syn.append(v)
        out.append(dict(system=c.get("system"), code=c.get("code"), display=c.get("display") or "",
                        synonyms=syn[:4], inactive=bool(c.get("inactive"))))
    out.sort(key=lambda r: r["inactive"])  # active codes first, in the order of the server
    return out, body.get("expansion", {}).get("total")


def sources(ws):
    """Where codes can be searched: [dict(id, label, where NTS | local, systems)]. The FENIX CodeSystems
    of one family (the DBC-diagnoses per specialism) are one source."""
    out = [dict(id=s, label=l, where="NTS", systems=[s]) for l, s, _ in NTS_SYSTEMS]
    fam = {}
    for url, e in T.fenix_entries(ws.fenix).items():
        fam.setdefault(e["key"], []).append(url)
    titles = {cs["url"]: cs.get("title") or cs["id"] for cs in ws.fenix}
    for key, urls in sorted(fam.items()):
        label = titles[urls[0]] if len(urls) == 1 else re.sub(r"\s+specialisme\s+\S+", "", titles[urls[0]]) + " (alle specialismen)"
        out.append(dict(id="fenix:" + key, label=label, where="local", systems=sorted(urls)))
    for cs in ws.defs["cs"].values():
        if cs.get("url") and cs.get("content", "complete") == "complete":
            out.append(dict(id=cs["url"], label=cs.get("title") or cs["id"], where="local", systems=[cs["url"]]))
    decor = sorted(ws.decor().items(), key=lambda x: x[1]["name"].lower())
    names = [r["name"] for _, r in decor]
    for url, r in decor:  # one name for several code systems: their OIDs tell them apart
        label = r["name"] if names.count(r["name"]) == 1 else f"{r['name']} ({r['id'].rsplit('.', 2)[-2]}.{r['id'].rsplit('.', 1)[-1]})"
        out.append(dict(id="decor:" + r["id"], label=label, where="ART-DECOR", systems=[url]))
    return out


def search(source, text):
    text = (text or "").strip()
    if source in UCUM_SEARCH and text:  # a unit can be one character: g, L, %
        return UCUM_SEARCH[source](WS.fresh(), text)
    if len(text) < 2:
        raise UIError("type at least 2 characters")
    nts = {s: vs for _, s, vs in NTS_SYSTEMS}
    ws = WS.fresh()
    if source in nts:
        rows, total = nts_expand(nts[source], text)
        return dict(rows=_labelled(ws, rows), total=total, source="NTS")
    src = next((x for x in sources(ws) if x["id"] == source), None)
    if not src or src["where"] not in ("local", "ART-DECOR"):
        raise UIError(f"unknown source {source}")
    systems = set(src["systems"])
    if src["where"] == "ART-DECOR":
        try:
            pool = [dict(ws.decor_cs(s), url=s) for s in systems]
        except S.SyncError as e:
            raise UIError(f"ART-DECOR: {e}")
    else:
        pool = [cs for cs in ws.fenix + list(ws.defs["cs"].values()) if cs.get("url") in systems]
    words = text.lower().split()
    today = datetime.date.today().isoformat()
    rows = []
    for cs in pool:
        for c in T._index(cs.get("concept", [])).values():
            hay = f"{c['code']} {c.get('display', '')} " + " ".join(d.get("value", "") for d in c.get("designation", []))
            if all(w in hay.lower() for w in words):
                end = T._prop(c, "retirementDate") or T._prop(c, "expirationDate")
                status = str(T._prop(c, "status") or "").lower()
                rows.append(dict(system=cs["url"], code=c["code"], display=c.get("display", ""), synonyms=[],
                                 inactive=bool(end and str(end)[:10] < today) or status in ("retired", "deprecated", "inactive")))
    rows.sort(key=lambda r: r["inactive"])
    return dict(rows=_labelled(ws, rows[:200]), total=len(rows), source=src["label"])


# ---------------------------------------------------------------------------
# What a filter offers: the codes of its value set, fixed choices, and where to search
# ---------------------------------------------------------------------------
def _known_displays(ws):
    """(system, code) -> display as the definitions write it: the codes of the ObservationDefinitions, the
    concepts of the ValueSets and the codings of the data requirements."""
    known = getattr(ws, "_displays", None)
    if known is None:
        known = ws._displays = {}
        for od in ws.defs["od"].values():
            for c in od.get("code", {}).get("coding", []):
                if c.get("display"):
                    known.setdefault((c.get("system"), c.get("code")), c["display"])
        for vs in ws.defs["vs"].values():
            for inc in vs.get("compose", {}).get("include", []):
                for c in inc.get("concept", []):
                    if c.get("display"):
                        known.setdefault((inc.get("system"), c["code"]), c["display"])
        for k, v in ws.defs["display"].items():
            known.setdefault(k, v)
    return known


def _display(ws, system, code, lookup=False):
    """The display of a code: from its code system as the generator loads it (the repository, FENIX, the
    FHIR packages, the cached $lookup answers), else as the definitions write it. With lookup, a code that
    is not known here is asked from the terminology server ($lookup, cached)."""
    src = ws.source(system) if system else None
    c = src.concepts.get(code) if src else None
    d = (c or {}).get("display") or _known_displays(ws).get((system, code))
    if not d and lookup and src and src.lookup:
        d = src.get(code).get("display")
    return d or ""


LOOKUP_DISPLAYS = 25  # at most this many codes of one list are looked up on the server for their display


def _codesystem(ws, system):
    """A complete CodeSystem from the repository, FENIX or the FHIR packages, or None."""
    for cs in list(ws.defs["cs"].values()) + ws.fenix:
        if cs.get("url") == system and cs.get("content", "complete") == "complete":
            return cs
    hit = T.package_codesystems(ws.pkgs, {system}).get(system)
    if hit:
        return hit[0]
    try:
        cs = ws.decor_cs(system)
    except S.SyncError:
        return None
    return cs if cs and cs.get("content", "complete") == "complete" else None


def expand(ws, url, limit=2000, _seen=()):
    """(rows, complete): the codes of a ValueSet as far as they can be listed here. A filter is-a /
    descendent-of becomes one row with below=True; anything else that cannot be listed makes it incomplete."""
    vs = ws.vsets.get(url) if url not in _seen else None
    if vs is None:
        return [], False
    rows, complete = [], True
    compose = vs.get("compose")
    if not compose:
        contains = vs.get("expansion", {}).get("contains")
        rows = [dict(system=c.get("system"), code=c.get("code"), display=c.get("display") or "") for c in contains or []]
        return rows, contains is not None
    for inc in compose.get("include", []):
        system = inc.get("system")
        if system:
            for c in inc.get("concept", []):
                rows.append(dict(system=system, code=c["code"], display=c.get("display") or _display(ws, system, c["code"])))
            for f in inc.get("filter", []):
                if f.get("property") == "concept" and f.get("op") in ("is-a", "descendent-of"):
                    rows.append(dict(system=system, code=f["value"], display=_display(ws, system, f["value"]), below=True))
                else:
                    complete = False
            if not inc.get("concept") and not inc.get("filter"):  # the whole code system
                cs = _codesystem(ws, system)
                concepts = list(T._index(cs.get("concept", [])).values()) if cs else []
                if not cs or len(concepts) > limit:
                    complete = False
                else:
                    rows += [dict(system=system, code=c["code"], display=c.get("display") or "") for c in concepts]
        for v in inc.get("valueSet", []):
            sub, ok = expand(ws, v, limit, _seen + (url,))
            rows += sub
            complete = complete and ok
    excluded = {(e.get("system"), c["code"]) for e in compose.get("exclude", []) for c in e.get("concept", [])}
    seen, out = set(), []
    for r in rows:
        k = (r["system"], r["code"], bool(r.get("below")))
        if k not in seen and (r["system"], r["code"]) not in excluded:
            seen.add(k)
            out.append(r)
    missing = [r for r in out[:limit] if not r["display"]]
    if not _seen and len(missing) <= LOOKUP_DISPLAYS:  # once, for the whole list
        for r in missing:
            r["display"] = _display(ws, r["system"], r["code"], lookup=True)
    return out[:limit], complete and len(out) <= limit


def own_binding(ws, rt, path):
    """The SAN profile's own binding of an element (a total ValueSet included), else the upper bound."""
    san = G.san_profile(ws.defs, rt)
    for e in (san or {}).get("differential", {}).get("element", []):
        if e.get("id") == f"{rt}.{path}" and e.get("binding", {}).get("valueSet"):
            return e["binding"]["valueSet"], e["binding"]["strength"], san["name"]
    return ws.bounds.binding(rt, path)


def options(resource, param):
    """For one filter: how its value is given (codes, choice, date, value), the codes of the element's
    value set (the list), whether a new code needs a new ObservationDefinition, and where to search."""
    ws = WS.fresh()
    param = param or ""
    info = next((p for p in resource_info(resource)["params"] if p["name"] == param.split(":")[0]), None)
    if info and "." in param.split(":", 1)[-1] and G.token_target(resource, param):
        info = dict(info, kind="codes", type="token")  # chained, condition:Condition.code: the codes of the target
    if not info:
        raise UIError(f"'{param}' is not a search parameter of {resource}")
    out = dict(param=param, kind=info["kind"], element=f"{resource}.{info['element']}", list=[], complete=False,
               listed=None, bound=None, od=False, sources=[])
    if info["type"] != "token":
        return out
    t = G.token_target(resource, param)
    rt, path = t["rt"], t["path"]
    out["element"] = f"{rt}.{path}"
    own, upper = own_binding(ws, rt, path), ws.bounds.binding(rt, path)
    if own:
        rows, complete = expand(ws, own[0])
        vs = ws.vsets.get(own[0]) or {}
        if not (vs.get("title") or vs.get("name")):  # the value set the generator builds in memory has no title
            vs = next((v for v in ws.defs["vs"].values() if v.get("url") == own[0]), vs)
        out.update(list=_labelled(ws, rows), complete=complete,
                   listed=dict(url=own[0], strength=own[1], where=own[2], title=vs.get("title") or vs.get("name") or own[0]))
    if upper:
        out["bound"] = dict(url=upper[0], strength=upper[1], where=upper[2])
        target = G.editable_vs(ws.defs, ws.res, upper[0])
        out["od"] = bool(target and target[0] == "od")
    if info["kind"] == "value" and own and own[1] == "required" and out["complete"] and out["list"]:
        out["kind"] = "choice"  # a code element with a fixed list (status): pick from it
    allowed = None
    if upper and upper[1] == "required" and not out["od"]:  # a new code of the measurements: a new ObservationDefinition
        allowed = ws.vsets.systems(upper[0])
    out["sources"] = [x for x in sources(ws) if allowed is None or set(x["systems"]) & allowed]
    ws.save()
    return out


def hierarchy(code):
    """Parents and children of a SNOMED CT concept (ECL >! and <! on the NTS)."""
    parents, _ = nts_expand(f"{SNOMED}?fhir_vs=ecl/" + urllib.parse.quote(f">! {code}"), count=50)
    children, total = nts_expand(f"{SNOMED}?fhir_vs=ecl/" + urllib.parse.quote(f"<! {code}"), count=100)
    return dict(parents=parents, children=children, children_total=total)


# ---------------------------------------------------------------------------
# Check one code
# ---------------------------------------------------------------------------
def check(system, code, rt=None, el=None, resource=None, param=None):
    """The code, checked for the element rt.el or for the element a filter parameter searches on."""
    if not system or not code:
        raise UIError("system and code are needed")
    if resource and param:
        t = G.token_target(resource, param)
        if not t:
            raise UIError(f"{resource}?{param} is not a token search parameter")
        rt, el = t["rt"], t["path"]
    ws = WS.fresh()
    d = ws.defs
    out = dict(system=system, code=code, element=f"{rt}.{el}" if rt and el else None)
    src = ws.source(system)
    if src is None:
        why = ws.reg.why(system)
        out["exists"] = dict(state="unknown", message=why[1] if why else "no source for this code system")
    else:
        info = src.get(code)
        if "unchecked" in info:
            out["exists"] = dict(state="unknown", message=info["unchecked"])
        elif not info["found"]:
            out["exists"] = dict(state="no", message=info.get("message"), where=src.where)
        else:
            out["exists"] = dict(state="yes", display=info.get("display"), designations=info.get("designations", []),
                                 inactive=info.get("inactive"), start=info.get("start"), end=info.get("end"),
                                 where=src.where)
    display = (out["exists"].get("display") or d["display"].get((system, code)) or "")
    out["fsh"] = G.fsh_coding(system, code, display, ws.aliases)
    out["token"] = f"{system}|{code}"
    if rt and el:
        b = ws.bounds.binding(rt, el)
        if not b:
            out["binding"] = dict(state="none", message=f"{rt}.{el} has no binding: every code is allowed")
        else:
            url, strength, where = b
            ok, how = ws.vsets.member(url, system, code, ws.sources) if strength == "required" else (None, "")
            target = G.editable_vs(d, ws.res, url)
            out["binding"] = dict(url=url, strength=strength, where=where, how=how,
                                  state={True: "yes", False: "no", None: "unknown"}[ok] if strength == "required" else "open",
                                  editable=target[1] if target and target[0] == "vs" else None,
                                  od=bool(target and target[0] == "od"))
    out["used"] = used_in(ws, system, code)
    out["below"] = has_children(ws, system, code) if out["exists"]["state"] != "no" else False
    ws.save()
    return out


def has_children(ws, system, code):
    """Whether the code has codes below it, so that :below (is-a) selects more than the code itself: the
    hierarchy of a complete local CodeSystem, else the child property on the NTS ($lookup). None when
    nobody can tell."""
    cs = _codesystem(ws, system)
    if cs is not None:
        def walk(concepts):
            for c in concepts:
                if c.get("code") == code:
                    return bool(c.get("concept"))
                hit = walk(c.get("concept", []))
                if hit is not None:
                    return hit
            return None
        nested = walk(cs.get("concept", []))
        if nested:
            return True
        parents = any(p.get("code") in ("parent", "subsumedBy") and (p.get("valueCode") or p.get("valueString")) == code
                      for c in T._index(cs.get("concept", [])).values() for p in c.get("property", []))
        return parents or (False if nested is not None else None)
    if system not in SYSTEM_NAMES or system == "http://unitsofmeasure.org":
        return None
    url = f"{S.NTS_BASE}/CodeSystem/$lookup?" + urllib.parse.urlencode({"system": system, "code": code, "property": "child"})
    try:
        body = S.get_json(url, dict(source="nts"))
    except S.SyncError:
        return None
    return any(p.get("name") == "property" and any(x.get("valueCode") == "child" for x in p.get("part", []))
               for p in body.get("parameter", []))


def used_in(ws, system, code):
    d, used = ws.defs, []
    obs = G.observation_codes_vs(d, ws.res.canonical)
    for vs_id, vs in sorted(list(d["vs"].items()) + [(obs["id"], obs)], key=lambda x: x[0]):
        for part in ("include", "exclude"):
            for inc in vs.get("compose", {}).get(part, []):
                if inc.get("system") == system and any(c["code"] == code for c in inc.get("concept", [])):
                    loc = d["loc"].get(("vs", vs_id)) or (None,)
                    used.append(dict(kind="ValueSet", id=vs_id, title=vs.get("title") or vs_id, file=loc[0],
                                     note="exclude" if part == "exclude" else
                                     ("generated" if loc[0] and G.is_generated_file(loc[0]) else "")))
    fcodes, _ = G.filter_codes(d, ws.bounds)
    for f in fcodes:
        if f["system"] == system and f["code"] == code:
            used.append(dict(kind="filter", id=f["by"][1], title=f["owner"], file=None, note=f["modifier"] or ""))
    for od_id, od in sorted(d["od"].items()):
        if any(c.get("system") == system and c.get("code") == code for c in od.get("code", {}).get("coding", [])):
            used.append(dict(kind="ObservationDefinition", id=od_id, title=od.get("title") or od_id,
                             file=d["src"].get(("od", od_id)), note=""))
    return used


# ---------------------------------------------------------------------------
# Writing FSH
# ---------------------------------------------------------------------------
def _fsh_file(rel):
    if not rel:
        raise UIError("the FSH file of this definition is not known")
    f = (G.FSH_DIR / rel).resolve()
    if G.FSH_DIR.resolve() not in f.parents or "generated" in f.relative_to(G.FSH_DIR.resolve()).parts:
        raise UIError(f"will not write {rel}")
    return f


def _lines(f):
    text = f.read_text(encoding="utf-8")
    return text.split("\n"), text.endswith("\n")


def _write(f, lines):
    f.write_text("\n".join(lines), encoding="utf-8", newline="\n")
    return str(f.relative_to(ROOT)).replace("\\", "/")


def _token_param(resource, param):
    t = G.token_target(resource, param or "")
    if not t:
        raise UIError(f"'{param}' is not a token search parameter of {resource}")
    if t["modifier"] in G.NO_CODES:
        raise UIError(f"'{param}' takes no codes")
    return t


def _target_file(folder, name):
    if folder:
        if folder not in WS.fresh().defs["dataset"]:
            raise UIError(f"unknown dataset {folder}")
        return G.FSH_DIR / "datasets" / folder / name
    return G.DEF_DIR / name


def _append(f, block, header):
    text = f.read_text(encoding="utf-8").rstrip("\n") + "\n\n" if f.exists() else header + "\n\n"
    line = text.count("\n") + 1
    f.write_text(text + "\n".join(block) + "\n", encoding="utf-8", newline="\n")
    return dict(file=str(f.relative_to(ROOT)).replace("\\", "/"), line=line)


def _new_id(prefix, text, taken):
    base = prefix + (re.sub(r"[^a-z0-9]+", "-", text.lower()).strip("-")[:40].rstrip("-") or "code")
    i, n = base, 2
    while i in taken:
        i, n = f"{base}-{n}", n + 1
    return i


DATATYPES = ("Quantity", "CodeableConcept", "string", "boolean", "integer", "dateTime")

# The ValueSets of the Santeon ART-DECOR project, offered as answers of a coded ObservationDefinition
DECOR_PROJECT = "san-gen-"
DECOR_API = "https://decor.nictiz.nl/exist/apps/api"
DECOR_CANONICAL = "http://decor.nictiz.nl/fhir/ValueSet/"  # without --effectiveDate: the generator pins the version
DECOR_LIST = S.CACHE_DIR / f"decor-valuesets-{DECOR_PROJECT.rstrip('-')}.json"
DECOR_MAX_AGE = datetime.timedelta(days=1)
DECOR_SKIP = {"cancelled", "deprecated", "rejected"}


def decor_valuesets(refresh=False):
    """The ValueSets of the ART-DECOR project DECOR_PROJECT: its own and those it refers to (zibs), the
    latest version of each, without the cancelled, deprecated and rejected ones. Kept for a day in
    terminology-cache/; when ART-DECOR cannot be reached the older copy is used."""
    cached = None
    if DECOR_LIST.exists():
        cached = json.loads(DECOR_LIST.read_text(encoding="utf-8"))
        age = datetime.datetime.now() - datetime.datetime.fromtimestamp(DECOR_LIST.stat().st_mtime)
        if age < DECOR_MAX_AGE and not refresh:
            return cached
    url = f"{DECOR_API}/valueset?" + urllib.parse.urlencode({"prefix": DECOR_PROJECT})
    try:
        body = S.get_json(url)
    except S.SyncError:
        if cached:
            return dict(cached, stale=True)
        raise
    rows = []
    for v in body.get("valueSet", []):
        oid = v.get("id") or v.get("ref")
        if not oid or v.get("statusCode") in DECOR_SKIP:
            continue
        rows.append(dict(id=oid, name=v.get("displayName") or v.get("name") or oid,
                         project=v.get("ident") or DECOR_PROJECT, status=v.get("statusCode") or "",
                         effective=v.get("effectiveDate") or "", version=v.get("versionLabel") or "",
                         url=DECOR_CANONICAL + oid))
    rows.sort(key=lambda r: (r["project"] != DECOR_PROJECT, r["name"].lower()))
    out = dict(project=DECOR_PROJECT, fetched=datetime.datetime.now().isoformat(timespec="seconds"), rows=rows)
    DECOR_LIST.parent.mkdir(parents=True, exist_ok=True)
    DECOR_LIST.write_text(json.dumps(out, ensure_ascii=False, indent=1), encoding="utf-8")
    return out


# The CodeSystems of the project (S.decor_project_codesystems): searched in the copy of this version
def decor_codesystem(row):
    """The FHIR CodeSystem of a row of S.decor_project_codesystems(), from terminology-cache/ (one file per version),
    else downloaded from ART-DECOR. Raises S.SyncError when it cannot be downloaded."""
    eff = re.sub(r"\D", "", row["effective"])
    f = S.CACHE_DIR / ("decor-CodeSystem-" + row["id"] + "--" + eff + ".json")
    if f.exists():
        return json.loads(f.read_text(encoding="utf-8"))
    pinned = S.OUT_DIR / f"CodeSystem-{row['id']}--{eff}.json"  # the generator's copy (S.out_file), same version
    if pinned.exists():
        return json.loads(pinned.read_text(encoding="utf-8"))
    try:
        cs = S.get_json(f"{S.DECOR_BASE}/CodeSystem/{row['id']}?_format=json")
    except S.SyncError:
        older = sorted(S.OUT_DIR.glob(f"CodeSystem-{row['id']}--*.json"))  # ART-DECOR down: an older version
        if older:
            return json.loads(older[-1].read_text(encoding="utf-8"))
        raise
    if cs.get("resourceType") != "CodeSystem":
        raise S.SyncError(f"ART-DECOR has no CodeSystem {row['id']} (answered with {cs.get('resourceType')})")
    f.parent.mkdir(parents=True, exist_ok=True)
    f.write_text(json.dumps(cs, ensure_ascii=False), encoding="utf-8")
    return cs


# ---------------------------------------------------------------------------
# A new code in a CodeSystem of the ART-DECOR project (DECOR_USERNAME / DECOR_PASSWORD in .env)
# ---------------------------------------------------------------------------
DECOR_EDITABLE = M.EDITABLE


def _decor_path(row):
    return M.cs_path(row["id"], row["effective"])


def _decor_native(row):
    """The CodeSystem as ART-DECOR keeps it (not the FHIR rendering, not a cached copy): its codedConcepts."""
    return M.native(row["id"], row["effective"])


def _decor_row(system):
    row = WS.fresh().decor().get(system)
    if row is None:
        raise UIError(f"{system} is not a CodeSystem of the ART-DECOR project {DECOR_PROJECT.rstrip('-')}")
    return row


def _next_codes(codes):
    """{prefix: the next free code} per numbered series (AC_000012 -> AC_000013), the series of the most
    recent code first."""
    series = {}
    for c in codes:
        m = re.fullmatch(r"(.*?)(\d+)", c)
        if m:
            p, n = m.groups()
            width, high = series.get(p, (0, -1))
            series[p] = (max(width, len(n)), max(high, int(n)))
    order = []
    for c in reversed(codes):
        m = re.fullmatch(r"(.*?)(\d+)", c)
        if m and m.group(1) not in order:
            order.append(m.group(1))
    taken = set(codes)
    out = {}
    for p in order:
        width, n = series[p][0], series[p][1] + 1
        while f"{p}{n:0{width}d}" in taken:
            n += 1
        out[p] = f"{p}{n:0{width}d}"
    return out


def decor_newcode(system):
    """What the page needs to add a code to an ART-DECOR CodeSystem: its name, status, a proposed code per
    numbered series, the language of its displays, and whether the page server can sign in."""
    row = _decor_row(system)
    cs, concepts = _decor_native(row)
    codes = [c.get("code") for c in concepts if c.get("code")]
    langs = [d.get("language") for c in concepts for d in c.get("designation") or [] if d.get("language")]
    status = cs.get("statusCode") or row["status"]
    return dict(system=system, id=row["id"], name=cs.get("displayName") or row["name"], effective=row["effective"],
                status=status, editable=status in DECOR_EDITABLE, count=len(codes),
                next=[dict(prefix=p, code=c) for p, c in _next_codes(codes).items()],
                last=[dict(code=c.get("code"), display=next((d.get("displayName") for d in c.get("designation") or []), ""))
                      for c in concepts[-5:]],
                language=max(set(langs), key=langs.count) if langs else "nl-NL",
                signed=M.signed(),
                url=f"{DECOR_API}{_decor_path(row)}/$view")


def _refresh_decor_copies(ws, system, row):
    """After a change on ART-DECOR: the copies of this CodeSystem again, because its effective date (and so
    the name of every copy) stays the same when a code is added."""
    f = S.CACHE_DIR / ("decor-CodeSystem-" + row["id"] + "--" + re.sub(r"\D", "", row["effective"]) + ".json")
    f.unlink(missing_ok=True)
    with ws.lock:
        ws._decor_cs.pop(system, None)
        ws.sources.pop(system, None)
        ws._displays = None
        e = ws.reg.lock.get(S.unversioned(system))
        if e and e.get("decor_id") == row["id"]:  # pinned for the generator: download the pinned version again
            S.write_vs(e, S.pinned_fetch(e))
            ws.reg._res.pop(S.unversioned(system), None)
    return decor_codesystem(row)


def decor_mirror(apply=False, force=False):
    """What decor-push does with the CodeSystems and ValueSets of decor-push.yaml; with apply, do it. The
    ValueSets stay draft here: final is for a release (the workflow on a tag)."""
    ws = WS.fresh()

    def display(system, code):
        return _display(ws, system, code, lookup=True)
    info = dict(config=str(M.CONFIG.relative_to(ROOT)).replace("\\", "/"), version=M.ig_version())
    if not apply:
        steps = M.plan(ws.defs, display, ws.pkgs, force)
        ws.save()
        return dict(info, steps=_lean(steps), signed=M.signed())
    if not M.signed():
        raise UIError("DECOR_USERNAME and DECOR_PASSWORD are not set in .env")
    steps = M.apply(ws.defs, display, ws.pkgs, force, log=lambda *_: None)
    with ws.lock:
        ws._decor, ws._decor_cs = None, {}  # the project's list has changed
    ws.save()
    return dict(info, steps=_lean(steps), signed=True)


def _lean(steps):
    """The steps for the page, without the items of a ValueSet (sent as a count)."""
    return [{k: v for k, v in p.items() if k != "items"} for p in steps]


def decor_addcode(body):
    """Add one code to a CodeSystem of the ART-DECOR project (a JSON patch on the CodeSystem), check that
    ART-DECOR has it, and refresh the local copies so the page finds it."""
    system = (body.get("system") or "").strip()
    code = (body.get("code") or "").strip()
    display = (body.get("display") or "").strip()
    desc = (body.get("description") or "").strip()
    if not code or not display:
        raise UIError("a code and a display are needed")
    if re.search(r"[\s/|]", code):
        raise UIError(f"'{code}' is not a valid code: no spaces, / or |")
    ws = WS.fresh()
    row = _decor_row(system)
    cs, concepts = _decor_native(row)
    status = cs.get("statusCode") or row["status"]
    if status not in DECOR_EDITABLE:
        raise UIError(f"{row['name']} has status {status}: ART-DECOR does not change it in place")
    if any(c.get("code") == code for c in concepts):
        raise UIError(f"{code} is already in {row['name']}")
    lang = body.get("language") or "nl-NL"
    now = datetime.datetime.now().isoformat(timespec="seconds")
    concept = {"code": code, "statusCode": "draft", "level": "0", "type": "L",
               "designation": [{"language": lang, "type": "fsn", "displayName": display}]}
    if desc:
        concept["desc"] = [{"language": lang, "lastTranslated": now, "#text": desc}]
    patch = {"parameter": [{"op": "add", "path": f"/conceptList/codedConcept/{code}",
                            "value": {"codedConcept": concept}}]}
    M.write("PATCH", _decor_path(row), patch)
    _, after = _decor_native(row)
    if not any(c.get("code") == code for c in after):
        raise UIError(f"ART-DECOR accepted the change, but {code} is not in {row['name']}: check the CodeSystem on ART-DECOR")
    fhir = _refresh_decor_copies(ws, system, row)
    if code not in T._index(fhir.get("concept", [])):
        raise UIError(f"{code} is on ART-DECOR, but not yet in its FHIR rendering; try again in a minute")
    ws.save()
    return dict(system=system, code=code, display=display, name=row["name"])


def answers_block(ws, answers, title, taken=()):
    """The answers of a new coded ObservationDefinition: (validCodedValueSet.reference or None, the
    ValueSet to write as (id, FSH lines) or None, problems). Modes: vs (a ValueSet of the repository),
    url (a canonical, e.g. a ValueSet of the ART-DECOR project picked from the list), ecl (a SNOMED CT ECL query on the NTS), new (a new ValueSet
    of the codes picked one by one)."""
    mode = (answers or {}).get("mode") or ""
    if not mode:
        return None, None, []
    if mode == "vs":
        vs_id = answers.get("vs") or ""
        if vs_id not in ws.defs["vs"]:
            return None, None, [f"answers: choose a ValueSet ({vs_id or 'none chosen'})"]
        return f"ValueSet/{vs_id}", None, []
    if mode == "url":
        url = (answers.get("url") or "").strip().split("|")[0]
        if not re.match(r"https?://\S+$", url):
            return None, None, ["answers: the canonical URL starts with http:// or https://"]
        return url, None, []
    if mode == "ecl":
        ecl = (answers.get("ecl") or "").strip()
        if not ecl:
            return None, None, ["answers: write the ECL query"]
        return f"{SNOMED}?fhir_vs=ecl/" + urllib.parse.quote(ecl, safe=""), None, []
    if mode == "new":
        codes = [c for c in answers.get("codes") or [] if c.get("system") and c.get("code")]
        if not codes:
            return None, None, ["answers: add at least one code to the new ValueSet"]
        vs_id = _new_id("", f"{title} antwoorden", set(ws.defs["vs"]) | set(taken))
        name = "".join(w.capitalize() for w in vs_id.split("-"))
        block = [f"ValueSet: {name}", f"Id: {vs_id}", f"Title: {G.q('Antwoorden ' + title)}",
                 f"Description: {G.q('[INVULLEN] Toegestane antwoorden van ' + title + '. Added with _codeUI.py.')}",
                 "* ^status = #draft", "* ^experimental = false"]
        block += [f"* {G.fsh_coding(c['system'], c['code'], c.get('display') or '', ws.aliases)}" for c in codes]
        return f"ValueSet/{vs_id}", (vs_id, block), []
    return None, None, [f"answers: unknown mode {mode}"]


# ---------------------------------------------------------------------------
# Units (UCUM) of a new Quantity measurement
# ---------------------------------------------------------------------------
UCUM = "http://unitsofmeasure.org"
UCUM_COMMON = "http://hl7.org/fhir/ValueSet/ucum-common"  # in hl7.fhir.r4.core: about 1350 listed units
UCUM_SOURCES = [dict(id="ucum-common", label="UCUM, veelgebruikt", where="local", systems=[UCUM]),
                dict(id="ucum", label="UCUM-expressie", where="tx.fhir.org", systems=[UCUM], enter=True)]


def units_in_use(ws):
    """The units of the ObservationDefinitions, most used first: [dict(system, code, display, count)]."""
    seen = {}
    for od in ws.defs["od"].values():
        for c in od.get("quantitativeDetails", {}).get("unit", {}).get("coding", []):
            if c.get("code"):
                r = seen.setdefault((c.get("system") or UCUM, c["code"]),
                                    dict(system=c.get("system") or UCUM, code=c["code"], display=c.get("display") or "", count=0))
                r["count"] += 1
    return _labelled(ws, sorted(seen.values(), key=lambda r: (-r["count"], r["code"].lower())))


def _ucum_common(ws, text):
    """The units of ucum-common whose code or description has every word of text."""
    rows = getattr(ws, "_ucum_common", None)
    if rows is None:
        rows = ws._ucum_common = expand(ws, UCUM_COMMON, limit=5000)[0]
    words = text.lower().split()
    hits = [r for r in rows if all(w in f"{r['code']} {r['display']}".lower() for w in words)]
    hits.sort(key=lambda r: (r["code"] != text, r["code"].lower() != text.lower(), len(r["code"])))  # the exact code first, then the short ones
    return dict(rows=_labelled(ws, [dict(r, synonyms=[]) for r in hits[:200]]), total=len(hits), source="ucum-common")


def _ucum_expression(ws, text):
    """One UCUM expression as typed (kg/m2, mmol/mol, {score}), checked on tx.fhir.org ($lookup, cached)."""
    src = ws.source(UCUM)
    if src is None:
        raise UIError("no source for UCUM")
    info = src.get(text)
    if "unchecked" in info:
        raise UIError(f"UCUM could not be checked: {info['unchecked']}")
    ws.save()
    if not info["found"]:
        return dict(rows=[], total=0, source="ucum")
    words = [d for d in info.get("designations", []) if d and d != text and not d.startswith("(")]
    row = dict(system=UCUM, code=text, display=words[-1] if words else info.get("display") or text,
               synonyms=[d for d in info.get("designations", []) if d != text][:3])
    return dict(rows=_labelled(ws, [row]), total=1, source="ucum")


UCUM_SEARCH = {"ucum-common": _ucum_common, "ucum": _ucum_expression}


def od_block(ws, system, code, display, title, datatype, unit_code, category, taken=(), valid=None,
             unit_display=None, decimals=None):
    """(id, FSH lines) of a new ObservationDefinition. The fields that belong to the datatype: a Quantity its
    unit (UCUM) and decimal precision, a CodeableConcept its answers (valid); the others none."""
    if datatype and datatype not in DATATYPES:
        raise UIError(f"datatype must be one of {', '.join(DATATYPES)}")
    if decimals not in (None, ""):
        try:
            decimals = int(decimals)
        except (TypeError, ValueError):
            decimals = -1
        if not 0 <= decimals <= 10:
            raise UIError("the number of decimals must be a whole number from 0 to 10")
    title = title or display or code
    od_id = _new_id("od-", title, set(ws.defs["od"]) | set(taken or ()))
    block = [f"Instance: {od_id}", "InstanceOf: ObservationDefinition", "Usage: #definition", f"Title: {G.q(title)}",
             f"Description: {G.q('[INVULLEN] Added with _codeUI.py.')}"]
    if category:
        block.append(f"* category = $ObsCategory#{category}")
    block += [f"* code = {G.fsh_coding(system, code, display, ws.aliases)}", f"* preferredReportName = {G.q(title)}"]
    if datatype:
        block.append(f"* permittedDataType = #{datatype}")
    if datatype == "Quantity" and unit_code:
        block.append(f"* quantitativeDetails.unit = {G.fsh_coding(UCUM, unit_code, unit_display or unit_code, ws.aliases)}")
    if datatype == "Quantity" and decimals not in (None, ""):
        block.append(f"* quantitativeDetails.decimalPrecision = {decimals}")
    if datatype == "CodeableConcept" and valid:
        block.append(f"* validCodedValueSet.reference = {G.q(valid)}")
    if not datatype or (datatype == "Quantity" and not unit_code):
        block.append("// [INVULLEN] permittedDataType and, for a Quantity, quantitativeDetails.unit")
    if datatype == "CodeableConcept" and not valid:
        block.append("// [INVULLEN] validCodedValueSet: the allowed answers")
    return od_id, block


def _set_group(ws, dataset, req_id):
    """Point `* group = ` of the dataset at req_id; returns the file."""
    loc = ws.defs["loc"].get(("dataset", dataset))
    if not loc or not loc[1]:
        raise UIError(f"dataset {dataset} not found in the FSH (the requirement was written)")
    df = _fsh_file(loc[0])
    lines, _ = _lines(df)
    idx = [i for i in range(loc[1] - 1, loc[2]) if re.match(r"^\*\s*group\s*=", lines[i].strip())]
    if idx:
        lines[idx[0]] = f'* group = "{req_id}"'
    else:
        lines.insert(loc[2], f'* group = "{req_id}"')
    _write(df, lines)
    return str(df.relative_to(ROOT)).replace("\\", "/")


def _list_in_dataset(ws, dataset, req_id):
    """Add `* requirement[+] = "<req_id>"` after the dataset's last requirement line; returns the file."""
    loc = ws.defs["loc"].get(("dataset", dataset))
    if not loc or not loc[1]:
        raise UIError(f"dataset {dataset} not found in the FSH (the requirement was written)")
    df = _fsh_file(loc[0])
    lines, _ = _lines(df)
    idx = [i for i in range(loc[1] - 1, loc[2]) if re.match(r"^\*\s*requirement\[\+\]", lines[i].strip())]
    at = (idx[-1] + 1) if idx else loc[2]
    lines.insert(at, f'* requirement[+] = "{req_id}"')
    _write(df, lines)
    return str(df.relative_to(ROOT)).replace("\\", "/")


# ---------------------------------------------------------------------------
# Building a data requirement from a dataset
# ---------------------------------------------------------------------------
def group_resources(ws=None):
    """Resource types a Group criterion (member-filter) can use: every type with a SAN profile, also those
    the export has no generated profile for."""
    ws = ws or WS.fresh()
    return sorted(set(G.RESOURCES) | {p.get("type") for p in ws.defs["profile"].values()
                                      if p.get("type") and p.get("kind") == "resource"})


def resource_info(rt):
    """What a criterion on this resource type can use: its search parameters (how each takes its value:
    codes, a date or a plain value) and the elements that can be exported."""
    if rt not in group_resources():
        raise UIError(f"resource must be one of {', '.join(group_resources())}")
    G._core_search_params()
    params = []
    for (base, code), typ in sorted(G._SEARCH_PARAM_TYPES.items()):
        if base != rt or code.startswith("_"):
            continue
        kind = {"date": "date"}.get(typ, "value")
        if typ == "token":
            t = G.token_target(rt, code)
            if t and G.core_element_types(rt, t["path"]) & {"CodeableConcept", "Coding"}:
                kind = "codes"  # a code element (status) takes a plain value: active,finished
        params.append(dict(name=code, type=typ, element=G.param_field(rt, code), kind=kind))
    if rt not in G.RESOURCES:  # only in a Group: nothing is exported
        return dict(rt=rt, params=params, elements=[], keep=[], modelled=[], exported=False)
    spec = G.RESOURCES[rt]
    return dict(rt=rt, params=params, elements=spec["elements"], keep=sorted(spec["keep"]),
                modelled=modelled_elements(rt), exported=True)


def modelled_elements(rt):
    """The elements the SAN profile of the resource type names (input/fsh/fhir/), except those it closes
    (0..0): what the Santeon model already covers. The other elements exist in FHIR but are not modelled."""
    san = G.san_profile(WS.fresh().defs, rt)
    out = set()
    for e in (san or {}).get("differential", {}).get("element", []):
        parts = e.get("path", "").split(".")
        if len(parts) > 1 and not (len(parts) == 2 and e.get("max") == "0" and ":" not in e.get("id", "")):
            out.add(parts[1])
    return sorted(x for x in out if x in G.RESOURCES[rt]["elements"])


PARAM_NAME = re.compile(r"[A-Za-z][A-Za-z0-9_-]*(:[A-Za-z][A-Za-z0-9_.-]*)?")


def _source_fsh(ws, kind, item):
    """The FSH text of a definition as it stands in its file, or ''."""
    loc = ws.defs["loc"].get((kind, item))
    if not loc or not loc[1]:
        return ""
    lines, _ = _lines(_fsh_file(loc[0]))
    return "\n".join(lines[loc[1] - 1:loc[2]]).strip()


def _md(text):
    """A markdown value: one line quoted, several lines between triple quotes (as the files write it)."""
    return f'"""\n{text}\n"""' if "\n" in text else G.q(text)


def _source_block(ws, req_id):
    """(file, first line, last line, lines of the block) of an existing data requirement (1-based, inclusive)."""
    loc = ws.defs["loc"].get(("req", req_id))
    if not loc or not loc[1]:
        raise UIError(f"data requirement {req_id} not found in the FSH")
    f = _fsh_file(loc[0])
    lines, _ = _lines(f)
    return f, loc[1], loc[2], lines[loc[1] - 1:loc[2]]


# A rule with a comment behind it, outside its quoted strings: (the rule)(  // the comment)
TRAILING_COMMENT = re.compile(r'^(\*(?:[^"/]|"(?:[^"\\]|\\.)*"|/(?!/))*?)(\s+//.*)$')


def _header_and_comments(old):
    """The keyword lines of a block (Instance, InstanceOf, Usage, Title, Description, also a multi-line
    Description) and its comment lines, each comment run with the rule line it stood above."""
    header, comments, run, i, quoted = [], [], [], 0, False
    while i < len(old):
        line = old[i]
        if not quoted and line.startswith("*"):
            break
        header.append(line)
        if line.count('"""') % 2:
            quoted = not quoted
        i += 1
    trailing = {}  # a rule with a comment behind it: the rule -> the comment
    for line in old[i:]:
        m = TRAILING_COMMENT.match(line)
        rule = m.group(1).strip() if m else line.strip()
        if m:
            trailing[rule] = m.group(2)
        if line.strip().startswith("//"):
            run.append(line)
        elif run and line.strip():
            comments.append((run, rule))
            run = []
    if run:
        comments.append((run, None))
    return header, comments + [([c], ("trailing", r)) for r, c in trailing.items()]


def _with_comments(rules, comments):
    """Put each comment run back above the rule it stood above; runs whose rule is gone go first."""
    out, lost = list(rules), []
    for run, anchor in comments:
        if isinstance(anchor, tuple):  # a comment behind a rule
            at = next((k for k, r in enumerate(out) if r.strip() == anchor[1]), None)
            if at is None:
                lost.append("//" + run[0].split("//", 1)[1])
            else:
                out[at] += run[0]
            continue
        at = next((k for k, r in enumerate(out) if anchor is not None and r.strip() == anchor), None)
        if at is None:
            lost += run
        else:
            out[at:at] = run
    return out, lost


def build_requirement(body, ws):
    """The FSH a new data requirement of a dataset would write, and what is still missing (problems). Shared
    by the live preview and by saving, so the page shows exactly what is written."""
    problems, warnings = [], []
    edit = (body.get("edit") or "").strip()  # the id of an existing data requirement that is changed
    if edit and edit not in ws.defs["req"]:
        raise UIError(f"data requirement {edit} does not exist")
    group = body.get("kind") == "group"  # the Group of the dataset: its criteria become member-filters
    if edit:
        group = any(d.get("group") == edit for d in ws.defs["dataset"].values())
    allowed = group_resources(ws) if group else list(G.RESOURCES)
    dataset = body.get("dataset") or ""
    if dataset not in ws.defs["dataset"]:
        problems.append(f"unknown dataset {dataset or '(none)'}")
    req_id = edit or (body.get("id") or "").strip()
    if edit:
        pass  # the id stays: other definitions refer to it
    elif not req_id:
        problems.append("fill in an id")
    elif not re.fullmatch(r"[a-z0-9][a-z0-9-]*", req_id):
        problems.append("the id has lowercase letters, digits and hyphens only, e.g. k315-crohn-diagnose")
    elif req_id in ws.defs["req"]:
        problems.append(f"data requirement {req_id} exists already")
    shown_id = req_id or "<id>"
    title = (body.get("title") or "").strip() or shown_id
    desc = (body.get("description") or "").strip() or "[INVULLEN]"
    header, comments, version = None, [], "0.1.0"
    if edit:
        _, _, _, old = _source_block(ws, edit)
        header, comments = _header_and_comments(old)
        header = [f"Title: {G.q(title)}" if h.startswith("Title:") else h for h in header]
        version = ws.defs["req"][edit].get("version") or version
    block = [f"* id = {G.q(shown_id)}", f"* version = {G.q(version)}", f"* title = {G.q(title)}", f"* description = {_md(desc)}"]
    requires = [r for r in (body.get("requires") or []) if r]
    if group and requires:
        problems.append("a Group requirement cannot build on another requirement: the generator reads only its own criteria")
    for r in requires:
        if r not in ws.defs["req"]:
            problems.append(f"data requirement {r} does not exist")
        block.append(f'* requirement[+] = "{r}"')
    crits = body.get("criteria") or []
    if group and not crits:
        problems.append("a Group needs at least one criterion")
    elif not crits and not requires:
        problems.append("add a criterion or build on another data requirement")
    G._core_search_params()
    for n, c in enumerate(crits, 1):
        rt = c.get("resource")
        if rt not in allowed:
            problems.append(f"criterion {n}: {rt} can only be in a Group (the export has no profile for it)"
                            if rt in group_resources(ws) else f"criterion {n}: resource must be one of {', '.join(allowed)}")
            continue
        block.append(f"* criteria[+].resource = #{rt}")
        if not any((f.get("codes") or (f.get("value") or "").strip()) for f in c.get("filters") or []):
            warnings.append(f"criterion {n} has no filter: every patient with a {rt} is in the Group" if group else
                            f"criterion {n} has no filter: it releases every {rt} of the patients in the Group")
        for f in c.get("filters") or []:
            name = (f.get("name") or "").strip()
            if not PARAM_NAME.fullmatch(name) or not G._SEARCH_PARAM_TYPES.get((rt, name.split(":")[0])):
                problems.append(f"criterion {n}: '{name}' is not a search parameter of {rt}")
                continue
            codes, value = f.get("codes") or [], (f.get("value") or "").strip()
            if codes:
                try:
                    _token_param(rt, name)
                except UIError as e:
                    problems.append(f"criterion {n}: {e}")
                block.append(f'* criteria[=].param[+].name = "{name}"')
                for x in codes:
                    if not x.get("system") or not x.get("code"):
                        problems.append(f"criterion {n}, {name}: a code needs a system and a code")
                        continue
                    block.append(f"* criteria[=].param[=].coding[+] = "
                                 f"{G.fsh_coding(x['system'], x['code'], x.get('display') or '', ws.aliases)}")
            elif value:
                block += [f'* criteria[=].param[+].name = "{name}"', f"* criteria[=].param[=].value = {G.q(value)}"]
            # a filter without codes or a value is left out: the page shows it as empty
        els = [] if group else c.get("elements") or []  # the elements of a Group are not used
        bad = [e for e in els if e not in G.RESOURCES[rt]["elements"]]
        if bad:
            problems.append(f"criterion {n}: {', '.join(bad)} is not an element of {rt}")
        block += [f'* criteria[=].element[+] = "{e}"' for e in els if e not in bad]
    for p in body.get("post_filters") or []:
        d, x = (p.get("description") or "").strip(), (p.get("expression") or "").strip()
        if not d and not x:
            continue
        if not d:
            problems.append("a post filter needs a description")
        block.append(f"* postFilter[+].description = {G.q(d or '[INVULLEN]')}")
        if x:
            block.append(f"* postFilter[=].expression = {G.q(x)}")
    ods, vss, taken, vs_taken = [], [], [], []
    for o in body.get("new_ods") or []:  # codes of Observation.code that no ObservationDefinition has yet
        if not o.get("system") or not o.get("code"):
            problems.append("a new ObservationDefinition needs a system and a code")
            continue
        valid = None
        if o.get("datatype") == "CodeableConcept":
            valid, vs, more = answers_block(ws, o.get("answers"), o.get("title") or o.get("display") or o["code"], vs_taken)
            problems += more
            if vs:
                vs_taken.append(vs[0])
                vss.append(dict(id=vs[0], fsh="\n".join(vs[1])))
        try:
            od_id, od = od_block(ws, o["system"], o["code"], o.get("display") or "", o.get("title"), o.get("datatype"),
                                 (o.get("unit") or "").strip(), o.get("category"), set(ws.defs["od"]) | set(taken), valid,
                                 (o.get("unit_display") or "").strip() or None, o.get("decimals"))
        except UIError as e:
            problems.append(str(e))
            continue
        taken.append(od_id)
        ods.append(dict(id=od_id, fsh="\n".join(od)))
    inherited, todo = [], list(requires)
    while todo:  # what it builds on, and what that builds on
        r = todo.pop(0)
        if r in [i["id"] for i in inherited] or r not in ws.defs["req"]:
            continue
        inherited.append(dict(id=r, title=ws.defs["req"][r].get("title") or r, fsh=_source_fsh(ws, "req", r)))
        todo += ws.defs["req"][r].get("requirement", [])
    if header is None:
        header = [f"Instance: req-{shown_id}", "InstanceOf: DataRequirementDefinition", "Usage: #definition",
                  f"Title: {G.q(title)}", f"Description: {G.q(desc.splitlines()[0] if desc else desc)}"]
    block, lost = _with_comments(block, comments)
    if lost:
        warnings.append(f"{len(lost)} comment line(s) stood above a rule that changed: they move to the top of the block")
    block = lost + header + block
    loc = ws.defs["loc"].get(("dataset", dataset)) or (None,)
    old_group = (ws.defs["dataset"].get(dataset) or {}).get("group")
    if group and old_group and not edit:
        warnings.append(f"replaces the Group {old_group} of {dataset} (its definition stays in the file)")
    return dict(group=group, edit=edit, old_group=old_group if group and not edit else None,
                fsh="\n".join(block), id=req_id, ods=ods, vss=vss, inherited=inherited,
                problems=problems, warnings=warnings,
                file="input/fsh/" + ws.defs["loc"][("req", edit)][0] if edit else f"input/fsh/datasets/{dataset}/DataRequirements.fsh",
                od_file=f"input/fsh/datasets/{dataset}/ObservationDefinitions.fsh",
                vs_file=f"input/fsh/datasets/{dataset}/ValueSets.fsh",
                dataset_file=None if edit else loc[0],
                dataset_line=None if edit else f'* group = "{shown_id}"' if group else f'* requirement[+] = "{shown_id}"')


def requirement(req_id):
    """An existing data requirement as written: its FSH, file, where it is used and what it builds on."""
    ws = WS.fresh()
    r = ws.defs["req"].get(req_id or "")
    if r is None:
        raise UIError(f"unknown data requirement {req_id}")
    used = [dict(dataset=i, role="group" if d.get("group") == req_id else "requirement")
            for i, d in sorted(ws.defs["dataset"].items()) if d.get("group") == req_id or req_id in d.get("requirement", [])]
    used += [dict(requirement=i) for i, x in sorted(ws.defs["req"].items()) if req_id in x.get("requirement", [])]
    crits = []
    for c in r.get("criteria", []):
        params = []
        for p in c.get("param", []):
            codes = [dict(system=x.get("system"), code=x.get("code"),
                          display=x.get("display") or _display(ws, x.get("system"), x.get("code")),
                          slabel=system_label(ws, x.get("system"))) for x in p.get("coding", [])]
            params.append(dict(name=p.get("name"), value=p.get("value"), codes=codes))
        crits.append(dict(resource=c.get("resource"), params=params, elements=c.get("element", [])))
    return dict(id=req_id, title=r.get("title") or req_id, description=r.get("description") or "",
                file=(ws.defs["loc"].get(("req", req_id)) or [None])[0],
                fsh=_source_fsh(ws, "req", req_id), used=used, requires=r.get("requirement", []),
                resources=sorted({c["resource"] for c in r.get("criteria", [])}), criteria=crits,
                post_filters=[dict(description=x.get("description", ""), expression=x.get("expression", ""))
                              for x in r.get("postFilter", [])])


def try_ecl(ecl):
    """The first codes of a SNOMED CT ECL query on the NTS, and how many there are."""
    ecl = (ecl or "").strip()
    if not ecl:
        raise UIError("write an ECL query, e.g. << 77176002")
    rows, total = nts_expand(f"{SNOMED}?fhir_vs=ecl/" + urllib.parse.quote(ecl, safe=""), count=15)
    return dict(rows=rows, total=total)


def preview(body):
    return build_requirement(body, WS.fresh())


def add_dataset_requirement(body):
    """A new data requirement in datasets/<dataset>/DataRequirements.fsh, listed in the dataset, plus the new
    ObservationDefinitions its codes need."""
    ws = WS.fresh()
    b = build_requirement(body, ws)
    if b["problems"]:
        raise UIError("; ".join(b["problems"]))
    dataset = body["dataset"]
    for v in b["vss"]:  # the new answer ValueSets first: the ObservationDefinitions refer to them
        _append(_target_file(dataset, "ValueSets.fsh"), v["fsh"].split("\n"),
                "// Local ValueSets of this dataset, such as the answers of an ObservationDefinition.\n"
                "// Aliases: definitions/Aliases.fsh.")
    ods = []
    for o in b["ods"]:
        f = _target_file(dataset, "ObservationDefinitions.fsh")
        _append(f, o["fsh"].split("\n"), "// ObservationDefinitions of this dataset (see definitions/ObservationDefinitions.fsh).\n"
                                         "// Aliases: definitions/Aliases.fsh.")
        ods.append(o["id"])
    if b["edit"]:  # replace the block in its own file
        f, first, last, _ = _source_block(ws, b["edit"])
        lines, _ = _lines(f)
        lines[first - 1:last] = b["fsh"].split("\n")
        _write(f, lines)
        return dict(file=str(f.relative_to(ROOT)).replace("\\", "/"), line=first, dataset_file=None, id=b["id"],
                    ods=ods, vss=[v["id"] for v in b["vss"]], edited=True)
    f = _target_file(dataset, "DataRequirements.fsh")
    out = _append(f, b["fsh"].split("\n"), "// Data requirements of this dataset (see definitions/DataRequirements.fsh).\n"
                                           "// Aliases: definitions/Aliases.fsh.")
    out["dataset_file"] = (_set_group(ws, dataset, b["id"]) if b["group"]
                           else _list_in_dataset(ws, dataset, b["id"]))
    return dict(out, id=b["id"], ods=ods, vss=[v["id"] for v in b["vss"]])


def delete_requirement(body):
    """Remove a data requirement: its block from its FSH file and its `* requirement[+] = "<id>"` lines from
    the datasets that list it. Refused while it is the Group of a dataset or another requirement builds on it.
    The ObservationDefinitions and ValueSets added with it stay: other definitions may use them."""
    ws = WS.fresh()
    req_id = (body.get("id") or "").strip()
    if req_id not in ws.defs["req"]:
        raise UIError(f"unknown data requirement {req_id}")
    groups = sorted(i for i, d in ws.defs["dataset"].items() if d.get("group") == req_id)
    if groups:
        raise UIError(f"{req_id} is the Group of {', '.join(groups)}: give the dataset another Group first")
    users = sorted(i for i, x in ws.defs["req"].items() if req_id in x.get("requirement", []))
    if users:
        raise UIError(f"{', '.join(users)} build(s) on {req_id}: remove that link first")
    cuts = {}  # file -> 0-based line indexes to remove
    f, first, last, _ = _source_block(ws, req_id)
    lines, _ = _lines(f)
    block = set(range(first - 1, last))
    # one blank line around the block goes with it, so no double blank lines remain
    if last < len(lines) and not lines[last].strip():
        block.add(last)
    elif first >= 2 and not lines[first - 2].strip():
        block.add(first - 2)
    cuts[f] = block
    listed = []
    line_re = re.compile(r'^\*\s*requirement\[([^\]]*)\]\s*=\s*"' + re.escape(req_id) + r'"\s*(//.*)?$')
    for ds, d in sorted(ws.defs["dataset"].items()):
        if req_id not in d.get("requirement", []):
            continue
        loc = ws.defs["loc"].get(("dataset", ds))
        if not loc or not loc[1]:
            raise UIError(f"dataset {ds} not found in the FSH")
        df = _fsh_file(loc[0])
        dlines, _ = _lines(df)
        idx = [i for i in range(loc[1] - 1, loc[2]) if line_re.match(dlines[i].strip())]
        if not idx or any(line_re.match(dlines[i].strip()).group(1) != "+" for i in idx):
            raise UIError(f"cannot find `* requirement[+] = \"{req_id}\"` in dataset {ds} ({loc[0]}): remove it by hand")
        cuts.setdefault(df, set()).update(idx)
        listed.append(ds)
    files = []
    for cf, idx in cuts.items():
        cl, _ = _lines(cf)
        files.append(_write(cf, [x for i, x in enumerate(cl) if i not in idx]))
    return dict(id=req_id, files=files, datasets=listed)


def add(body):
    if body.get("target") != "datasetrequirement":
        raise UIError(f"unknown target {body.get('target')}")
    return add_dataset_requirement(body)


def last_exports():
    """The Group and export query per dataset of the last generation (temp/exports.json), or none."""
    if not G.EXPORTS_PREVIEW.exists():
        return dict(exports=[])
    return dict(exports=json.loads(G.EXPORTS_PREVIEW.read_text(encoding="utf-8")))


def generate():
    """Run the generator; on success also return per dataset its Group (FHIR JSON) and export query."""
    G.EXPORTS_PREVIEW.unlink(missing_ok=True)  # never show those of an earlier run
    r = subprocess.run([sys.executable, str(ROOT / "_generateFromDefinitions.py"), "--no-input", "--hide-exports"],
                       cwd=ROOT, capture_output=True, text=True, encoding="utf-8", errors="replace")
    ok = r.returncode == 0
    exports = json.loads(G.EXPORTS_PREVIEW.read_text(encoding="utf-8")) if ok and G.EXPORTS_PREVIEW.exists() else []
    return dict(ok=ok, output=ANSI.sub("", r.stdout + r.stderr), exports=exports)


# ---------------------------------------------------------------------------
# HTTP
# ---------------------------------------------------------------------------
class Handler(BaseHTTPRequestHandler):
    def log_message(self, fmt, *args):
        pass

    def _send(self, status, body, ctype="application/json; charset=utf-8"):
        data = body if isinstance(body, bytes) else json.dumps(body, ensure_ascii=False).encode("utf-8")
        self.send_response(status)
        self.send_header("Content-Type", ctype)
        self.send_header("Content-Length", str(len(data)))
        self.send_header("Cache-Control", "no-store")
        self.end_headers()
        self.wfile.write(data)

    def _run(self, fn):
        try:
            self._send(200, fn())
        except (UIError, G.DefinitionError, S.SyncError, T.TerminologyError) as e:
            self._send(400, dict(error=str(e)))
        except Exception as e:  # shown in the page; the server keeps running
            self._send(500, dict(error=f"{type(e).__name__}: {e}"))

    def do_GET(self):
        u = urllib.parse.urlparse(self.path)
        q = {k: v[0] for k, v in urllib.parse.parse_qs(u.query).items()}
        if u.path in ("/", "/index.html"):
            return self._send(200, PAGE.read_bytes(), "text/html; charset=utf-8")
        routes = {"/api/meta": meta,
                  "/api/search": lambda: search(q.get("source") or q.get("system"), q.get("q")),
                  "/api/options": lambda: options(q.get("resource"), q.get("param")),
                  "/api/hierarchy": lambda: hierarchy(q.get("code")),
                  "/api/resource": lambda: resource_info(q.get("rt")),
                  "/api/ecl": lambda: try_ecl(q.get("q")),
                  "/api/decor": lambda: decor_valuesets(q.get("refresh") == "1"),
                  "/api/decor/newcode": lambda: decor_newcode(q.get("system")),
                  "/api/decor/state": DECOR_CODESYSTEMS.state,
                  "/api/decor/mirror": lambda: decor_mirror(False, q.get("force") == "1"),
                  "/api/requirement": lambda: requirement(q.get("id")),
                  "/api/exports": last_exports,
                  "/api/check": lambda: check(q.get("system"), q.get("code"), q.get("rt"), q.get("el"),
                                              q.get("resource"), q.get("param"))}
        if u.path in routes:
            return self._run(routes[u.path])
        self._send(404, dict(error="not found"))

    def do_POST(self):
        if self.headers.get("X-Token") != TOKEN:  # only the page this server served may write
            return self._send(403, dict(error="missing or wrong token"))
        n = int(self.headers.get("Content-Length") or 0)
        body = json.loads(self.rfile.read(n) or b"{}")
        if self.path == "/api/add":
            return self._run(lambda: add(body))
        if self.path == "/api/delete":
            return self._run(lambda: delete_requirement(body))
        if self.path == "/api/preview":
            return self._run(lambda: preview(body))
        if self.path == "/api/generate":
            return self._run(generate)
        if self.path == "/api/decor/addcode":
            return self._run(lambda: decor_addcode(body))
        if self.path == "/api/decor/mirror":
            return self._run(lambda: decor_mirror(True, bool(body.get("force"))))
        self._send(404, dict(error="not found"))


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--port", type=int, default=8765)
    ap.add_argument("--no-browser", action="store_true")
    args = ap.parse_args()
    print("Compiling the definitions (cached when the FSH is unchanged) ...")
    WS.fresh()
    srv = ThreadingHTTPServer(("127.0.0.1", args.port), Handler)
    url = f"http://127.0.0.1:{args.port}/"
    print(f"Code lookup on {url}  (Ctrl+C stops)")
    if not args.no_browser:
        webbrowser.open(url)
    try:
        srv.serve_forever()
    except KeyboardInterrupt:
        pass


if __name__ == "__main__":
    main()
