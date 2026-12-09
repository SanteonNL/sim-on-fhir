#!/usr/bin/env python3
"""
_terminology.py

Validates every code the definitions use against the code system it claims to
come from. Used by _generateFromDefinitions.py.

Everything is translated to FHIR first; validation only reads FHIR CodeSystems. Per code
system the first source that has it, in this order:

  source                         FHIR CodeSystem it validates against
  this repository                every complete CodeSystem defined in the FSH
  FHIR packages                  every complete CodeSystem in hl7.fhir.r4.core and the
                                 dependencies of sushi-config.yaml (e.g. hl7.terminology.r4),
                                 exactly the versions SUSHI uses
  NZa table (nza-tables.yaml)    complete CodeSystems converted by
                                 `_syncDefinitions.py fetch` (Bundle in terminology-cache/)
  ART-DECOR (lock mode download) the pinned CodeSystem, downloaded like a ValueSet
  NTS, UCUM on tx.fhir.org       a fragment CodeSystem in terminology-cache/, grown from
  (lock mode lookup)             the $lookup answers; a code not in it yet is looked up
                                 once (--offline: never)
  ART-DECOR and the NTS are found by _syncDefinitions.Registry and pinned in
  terminology-lock.json.

  A system that no source has is an error. A code that could not be checked (a server that
  did not answer, offline) is a warning; with strict (CI) an error.

Which codes
  - the codes in the token search parameters of data requirements and datasets, with the
    criterion's lower date bound (a `ge<date>` parameter) when it has one; the generator
    derives the system of a code written without one from the element's binding;
  - every coding in the ObservationDefinitions (code, unit, components);
  - the codes listed in the local ValueSets.

Outcome per code
  error    the code is not in the code system (for a fragment: the server said so)
  error    the display is neither the concept's display, one of its designations nor an
           older description, when the entry has `display: error` (default, except for
           lookups: warning)
  warning  the code is valid at no moment between the lower date bound and today
           (effectiveDate / retirementDate of the concept): the filter selects it only
           if the source still uses it
  -        an expired, retired or inactive code is fine: the data is historical
           (secondary use), so a code that ever existed may occur
  error    no source has the code system
  warning  the code could not be checked (server unreachable, no sign-in, offline);
           an error with strict (CI)
A coding without display in a data requirement gets the code system's display.

ValueSets (class ValueSets) tells which code systems a binding allows and whether a code is a
member: locally from the compose (concepts, is-a / descendent-of on a CodeSystem with its
hierarchy, included value sets, value sets downloaded from ART-DECOR), else with
ValueSet/$validate-code on the NTS (cached in terminology-cache/validate-code.json).

For the NZa code systems a fragment CodeSystem with the codes in use is generated
(FSH), so the IG Publisher can validate against it too; no FHIR server offers them.

Standard library only.
"""

import datetime
import json
import re
from pathlib import Path

DATE_LOWER = re.compile(r"^ge(\d{4}-\d{2}-\d{2})")
PREVIOUS_DESCRIPTION = "eerdere NZa-omschrijving"


class TerminologyError(Exception):
    pass


# ---------------------------------------------------------------------------
# One FHIR CodeSystem as validation source
# ---------------------------------------------------------------------------
def _prop(concept, name):
    for p in concept.get("property", []):
        if p.get("code") == name:
            return next((v for k, v in p.items() if k.startswith("value")), None)
    return None


def _index(concepts, out=None, parents=None, parent=None):
    """{code: concept}, nested concepts included; `parents` collects {code: set of parent codes}
    from the nesting and from the properties parent / subsumedBy."""
    out = {} if out is None else out
    for c in concepts:
        out[c["code"]] = c
        if parents is not None:
            ps = parents.setdefault(c["code"], set())
            if parent:
                ps.add(parent)
            for p in c.get("property", []):
                if p.get("code") in ("parent", "subsumedBy") and p.get("valueCode"):
                    ps.add(p["valueCode"])
        _index(c.get("concept", []), out, parents, c["code"])
    return out


class CodeSystemSource:
    """Validates codes against one FHIR CodeSystem. With `lookup`, a code that is not in it is asked
    from the server and added (the CodeSystem is then a fragment that grows, saved by save())."""

    def __init__(self, cs, entry, where, lookup=None, cache_path=None, offline=False):
        self.cs, self.entry, self.where = cs, entry, where
        self.parents = {}
        self.concepts = _index(cs.get("concept", []), parents=self.parents)
        self.lookup, self.cache_path, self.offline = lookup, cache_path, offline
        self.failure, self.dirty = None, False

    def name(self):
        return self.cs.get("id") or self.entry["key"]

    def fragment(self):
        return self.entry.get("source") == "nza"

    def get(self, code):
        c = self.concepts.get(code)
        if c is None and self.lookup:
            if self.offline or self.failure:
                return dict(unchecked=self.failure or "offline, not looked up yet")
            try:
                r = self.lookup(self.entry, code)
            except Exception as e:  # SyncError from _syncDefinitions: unreachable, no sign-in, no $lookup
                self.failure = f"{self.entry['base']}: {e}"
                return dict(unchecked=self.failure)
            if not r["found"]:
                return dict(found=False, message=r.get("message") or f"not found on {self.entry['base']}")
            c = {"code": code, "display": r.get("display") or ""}
            if r.get("designations"):
                c["designation"] = [{"value": d} for d in r["designations"] if d]
            c["property"] = [{"code": "inactive", "valueBoolean": bool(r.get("inactive"))},
                             {"code": "checked", "valueDateTime": datetime.date.today().isoformat()}]
            self.cs.setdefault("concept", []).append(c)
            self.concepts[code] = c
            self.dirty = True
        if c is None:
            return dict(found=False, message=f"not in {self.where}")
        older, other = [], []
        for d in c.get("designation", []):
            (older if d.get("use", {}).get("display") == PREVIOUS_DESCRIPTION else other).append(d.get("value"))
        start, end = _prop(c, "effectiveDate"), _prop(c, "retirementDate") or _prop(c, "expirationDate")
        status = str(_prop(c, "status") or "").lower()
        return dict(found=True, display=c.get("display"), older=set(older), designations=other,
                    start=(start or "")[:10] or None, end=(end or "")[:10] or None,
                    inactive=_prop(c, "inactive") is True or status in ("retired", "deprecated", "inactive"))

    def subsumes(self, ancestor, code):
        """True when code is ancestor or below it, False when not, None when the hierarchy is not
        known here (a fragment of $lookup answers has no hierarchy)."""
        if self.lookup:
            return None
        if code == ancestor:
            return True
        seen, todo = set(), [code]
        while todo:
            for p in self.parents.get(todo.pop(), ()):
                if p == ancestor:
                    return True
                if p not in seen:
                    seen.add(p)
                    todo.append(p)
        return False

    def save(self):
        if self.dirty and self.cache_path:
            self.cs["count"] = len(self.cs.get("concept", []))
            self.cache_path.parent.mkdir(parents=True, exist_ok=True)
            self.cache_path.write_text(json.dumps(self.cs, ensure_ascii=False, indent=1) + "\n",
                                       encoding="utf-8", newline="\n")


def _lookup_fragment(entry, cache_dir):
    """The CodeSystem that holds the $lookup answers of an entry (empty fragment when new)."""
    path = Path(cache_dir) / f"CodeSystem-lookup-{entry['key']}.json"
    try:
        cs = json.loads(path.read_text(encoding="utf-8"))
        if cs.get("url") == entry["canonical"] and cs.get("version", "") == entry.get("version", ""):
            return cs, path
    except (OSError, ValueError):
        pass
    cs = {"resourceType": "CodeSystem", "id": f"lookup-{entry['key']}", "url": entry["canonical"],
          "status": "active", "content": "fragment",
          "description": f"Codes checked with CodeSystem/$lookup on {entry['base']}; built by _terminology.py.",
          "property": [{"code": "inactive", "uri": "http://hl7.org/fhir/concept-properties#inactive", "type": "boolean"},
                       {"code": "checked", "type": "dateTime", "description": "Date of the $lookup"}],
          "concept": []}
    if entry.get("version"):
        cs["version"] = entry["version"]
    return cs, path


def package_codesystems(package_dirs, needed):
    """{url: CodeSystem} of the complete CodeSystems in FHIR packages (the IG's FHIR version and its
    dependencies, as SUSHI downloaded them) whose url is in `needed`; read via each package's .index.json."""
    out = {}
    for d in package_dirs:
        try:
            index = json.loads((Path(d) / ".index.json").read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        for f in index.get("files", []):
            if f.get("resourceType") == "CodeSystem" and f.get("url") in needed and f["url"] not in out:
                cs = json.loads((Path(d) / f["filename"]).read_text(encoding="utf-8"))
                if cs.get("content", "complete") == "complete":
                    out[f["url"]] = (cs, Path(d).parent.name)
    return out


def family_pattern(canonical):
    """A regex for a family of code systems, e.g. urn:oid:...27.15.4.{specialisme}; None for one system."""
    if "{" not in canonical:
        return None
    return "^" + re.sub(r"\\\{[^}]*\\\}", "[^/|]+", re.escape(canonical)) + "$"


def load_sources(tables, cache_file, cache_dir, lookup, local=(), offline=False,
                 package_dirs=(), needed=(), resolve=None, resource=None):
    """{system: CodeSystemSource} for the systems in `needed`, from the first source that has it:

      1. this repository (every complete CodeSystem in the FSH) and the FHIR packages;
      2. the NZa tables (nza-tables.yaml, converted by _syncDefinitions.py fetch);
      3. resolve(system): the lock entry of ART-DECOR (downloaded: resource(entry)) or the NTS / a
         fallback server ($lookup per code, kept as a fragment in cache_dir).
    A system that none has gets no source; validate() reports it."""
    sources = {}
    for url, (cs, pkg) in package_codesystems(package_dirs, set(needed)).items():
        sources[url] = CodeSystemSource(cs, dict(key=cs.get("id", url), display="error"), f"package {pkg}")
    for cs in local:
        if cs.get("url") and cs.get("content", "complete") == "complete":
            sources[cs["url"]] = CodeSystemSource(cs, dict(key=cs["id"], display="error"),
                                                  f"local CodeSystem {cs['id']}")
    families = []
    for e in tables:  # the Bundle of CodeSystems converted from an NZa table
        f = cache_file(e)
        if not f.exists():
            raise TerminologyError(f"NZa table '{e['key']}' (v{e['version']}) is not downloaded: "
                                   f"run py -3 _syncDefinitions.py fetch")
        for be in json.loads(f.read_text(encoding="utf-8")).get("entry", []):
            cs = be["resource"]
            sources.setdefault(cs["url"], CodeSystemSource(cs, e, f"NZa v{e['version']}"))
        if family_pattern(e["canonical"]):
            families.append(family_pattern(e["canonical"]))
    for system in sorted(set(needed) - set(sources)):
        if resolve is None or any(re.match(p, system) for p in families):
            continue  # a specialism that is not in the table: reported by validate()
        e = resolve(system)
        if e is None:
            continue
        if e["mode"] == "lookup":  # servers often hold other wordings: a different display is a warning
            e = dict(e, display=e.get("display", "warning"))
            cs, path = _lookup_fragment(e, cache_dir)
            sources[system] = CodeSystemSource(cs, e, f"{e['base']}", lookup, path, offline)
        elif e["mode"] == "download":
            cs = resource(e) if resource else None
            if cs is not None:
                sources[system] = CodeSystemSource(cs, e, f"CodeSystem {system} ({e['source']}, {e['version']})")
    return sources


def save_sources(sources):
    for s in sources.values():
        s.save()


# ---------------------------------------------------------------------------
# Collecting the codes of the definitions
# ---------------------------------------------------------------------------
def _lower_bound(criterion):
    for p in criterion.get("param", []):
        m = DATE_LOWER.match(p.get("value", ""))
        if m:
            return m.group(1)
    return None


def _codings(x):
    """Every Coding-like {system, code} in a resource, walked recursively."""
    if isinstance(x, dict):
        if isinstance(x.get("system"), str) and isinstance(x.get("code"), str):
            yield x
        for v in x.values():
            yield from _codings(v)
    elif isinstance(x, list):
        for v in x:
            yield from _codings(v)


def collect(defs, filter_codes):
    """[(owner, system, code, display or None, lower date bound or None, display key or None)].

    filter_codes are the codes of the token search parameters of data requirements and datasets, as
    the generator reads them (dicts with owner, system, code, criterion): with the code system written
    out (system|code) or derived from the binding of the element the parameter searches. The display
    key is set for them: their display lives in defs['display'] and is filled in there when missing."""
    items = []
    for f in filter_codes:
        system, code = f["system"], f["code"]
        items.append((f["owner"], system, code, defs["display"].get((system, code)),
                      _lower_bound(f["criterion"]), (system, code)))
    for od_id, od in defs["od"].items():
        for c in _codings(od):
            items.append((f"ObservationDefinition {od_id}", c["system"], c["code"], c.get("display"), None, None))
    for vs_id, vs in defs["vs"].items():
        for inc in vs.get("compose", {}).get("include", []) + vs.get("compose", {}).get("exclude", []):
            for con in inc.get("concept", []):
                if inc.get("system"):
                    items.append((f"ValueSet {vs_id}", inc["system"], con["code"], con.get("display"), None, None))
    return items


# ---------------------------------------------------------------------------
# Validating
# ---------------------------------------------------------------------------
def validate(items, sources, display, today=None, why=None, strict=False):
    """Returns (errors, warnings, used, bad): used = {system: set of codes} of the NZa code systems,
    bad = {(system, code)} that failed or could not be checked here.

    A system that no source has is an error. A code that could not be checked (a server that did not
    answer, offline) is a warning; with strict an error. why(system) gives (definitive, reason) for a
    system without source."""
    today = (today or datetime.date.today()).isoformat()
    errors, warnings, used, seen, bad = [], [], {}, set(), set()
    unvalidated, unchecked = {}, {}
    # registered families of code systems, e.g. urn:oid:...27.15.4.{specialisme}: a system that fits the
    # pattern but is not in the table (a specialism that does not exist) is an error, not "not validated"
    families = {}
    for s in sources.values():
        pat = family_pattern(s.entry.get("canonical", ""))
        if pat:
            families[pat] = s.entry
    for owner, system, code, given, lower, dkey in items:
        src = sources.get(system)
        if not src:
            fam = next((e for pat, e in families.items() if re.match(pat, system)), None)
            if fam:
                errors.append(f"{owner} > {system}: not a code system of {fam['key']} "
                              f"v{fam['version']}; check the specialism in the system URL")
            else:
                unvalidated.setdefault(system, set()).add(code)
            bad.add((system, code))
            continue
        where = f"{owner} > {system}|{code} ({src.name()}):"
        info = src.get(code)
        if "unchecked" in info:
            unchecked.setdefault(info["unchecked"], set()).add(f"{system}|{code}")
            bad.add((system, code))
            continue
        if not info["found"]:
            errors.append(f"{where} does not exist, {info['message']}")
            bad.add((system, code))
            continue
        if src.fragment():
            used.setdefault(system, set()).add(code)
        # Secondary use of historical data: a code that ever existed is valid, expired or inactive.
        # Only a code that was valid at no moment in the period of the filter is reported: such a
        # filter selects nothing unless the source still records the code.
        start, end = info["start"], info["end"]
        if (end and lower and end < lower) or (start and start > today):
            warnings.append(f"{where} valid {start or '?'} to {end or 'now'}, so at no moment between "
                            f"{lower or 'ever'} and today: the filter selects it only if the source still uses it")
        if (owner, system, code) in seen:
            continue
        seen.add((owner, system, code))
        current = info["display"]
        if not given:
            if dkey and current:
                display[dkey] = current
        elif current and given != current and given not in info["designations"] and given not in info["older"]:
            if given.casefold() in {d.casefold() for d in [current, *info["designations"]] if d}:
                warnings.append(f"{where} display \"{given}\" differs only in case from \"{current}\"")
            else:
                msg = f"{where} display \"{given}\" does not match \"{current}\""
                (errors if src.entry.get("display", "error") == "error" else warnings).append(msg)
    unable = errors if strict else warnings
    for system, codes in sorted(unvalidated.items()):
        definitive, reason = (why(system) if why else None) or (True, "no source")
        (errors if definitive else unable).append(
            f"not validated: {system} ({len(codes)} codes: {', '.join(sorted(codes)[:5])}"
            f"{', ...' if len(codes) > 5 else ''}): {reason}")
    for reason, codes in unchecked.items():
        unable.append(f"not validated: {len(codes)} codes, {reason}")
    return errors, warnings, used, bad


# ---------------------------------------------------------------------------
# ValueSets: which code systems a binding allows, and whether a code is a member
# ---------------------------------------------------------------------------
def _unversioned(url):
    return (url or "").split("|")[0]


def package_resources(package_dirs, rtype):
    """{url: (path of the JSON file, package)} of one resource type in the FHIR packages; first wins."""
    out = {}
    for d in package_dirs:
        try:
            index = json.loads((Path(d) / ".index.json").read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        for f in index.get("files", []):
            if f.get("resourceType") == rtype and f.get("url") and f["url"] not in out:
                out[f["url"]] = (Path(d) / f["filename"], Path(d).parent.name)
    return out


class ValueSets:
    """Finds a ValueSet by canonical: first the given ones (the definitions, generated ones that are not
    compiled yet), then the FHIR packages, then the registry (ART-DECOR or the NTS, pinned in
    terminology-lock.json). Checks membership locally where the compose allows it, else with
    ValueSet/$validate-code on the NTS (registry.validate_code), cached in cache_path."""

    def __init__(self, local, package_dirs, registry=None, cache_path=None, offline=False):
        self.local = {_unversioned(vs["url"]): vs for vs in local if vs.get("url")}
        self.packages = package_resources(package_dirs, "ValueSet")
        self.reg, self.cache_path, self.offline = registry, cache_path, offline
        self.cache, self.dirty = {}, False
        if cache_path:
            try:
                self.cache = json.loads(Path(cache_path).read_text(encoding="utf-8"))
            except (OSError, ValueError):
                pass

    def get(self, url):
        u = _unversioned(url)
        if u in self.local:
            return self.local[u]
        hit = self.packages.get(u) or next((v for k, v in self.packages.items() if _unversioned(k) == u), None)
        if hit:
            vs = json.loads(hit[0].read_text(encoding="utf-8"))
            self.local[u] = vs
            return vs
        e = self.reg.get(url, "ValueSet") if self.reg else None
        vs = self.reg.resource(e) if e else None
        if vs:
            self.local[u] = vs
        return vs

    def systems(self, url, _seen=()):
        """The code systems a ValueSet draws its codes from, or None when that is not known here."""
        if url in _seen:
            return set()
        vs = self.get(url)
        if vs is None:
            return None
        out = set()
        for inc in vs.get("compose", {}).get("include", []):
            if inc.get("system"):
                out.add(inc["system"])
            else:
                for v in inc.get("valueSet", []):
                    s = self.systems(v, _seen + (url,))
                    if s is None:
                        return None
                    out |= s
        if not vs.get("compose"):  # no definition, only an expansion
            out |= {c["system"] for c in vs.get("expansion", {}).get("contains", []) if c.get("system")}
        return out or None

    def _filter(self, f, system, code, sources):
        op, prop, value = f.get("op"), f.get("property"), f.get("value")
        if prop == "concept" and op in ("is-a", "descendent-of", "="):
            if op == "=":
                return code == value
            src = sources.get(system)
            hit = src.subsumes(value, code) if src else None
            if hit is None:
                return None
            return hit and (op == "is-a" or code != value)
        if prop == "concept" and op == "in":
            return code in value.split(",")
        return None  # other filters (ECL, properties): not evaluated here

    def _part(self, part, system, code, sources, seen):
        """Whether one include/exclude matches: True, False or None (not known here)."""
        results = []
        if part.get("system"):
            if part["system"] != system:
                return False
            if part.get("concept"):
                results.append(code in {c["code"] for c in part["concept"]})
            for f in part.get("filter", []):
                results.append(self._filter(f, system, code, sources))
        for v in part.get("valueSet", []):
            results.append(self.member_local(v, system, code, sources, seen))
        if False in results:
            return False
        return None if None in results else True

    def member_local(self, url, system, code, sources, _seen=()):
        if url in _seen:
            return False
        vs = self.get(url)
        if vs is None:
            return None
        compose = vs.get("compose")
        if not compose:
            contains = vs.get("expansion", {}).get("contains")
            if contains is None:
                return None
            return any(c.get("system") == system and c.get("code") == code for c in contains)
        seen = _seen + (url,)
        inc = [self._part(p, system, code, sources, seen) for p in compose.get("include", [])]
        exc = [self._part(p, system, code, sources, seen) for p in compose.get("exclude", [])]
        if True in exc:
            return False
        if True in inc:
            return None if None in exc else True
        return None if None in inc else False

    def member(self, url, system, code, sources):
        """(True | False | None, how): None when neither here nor on a server it can be decided."""
        hit = self.member_local(url, system, code, sources)
        if hit is not None:
            return hit, "local"
        key = f"{_unversioned(url)}|{system}|{code}"
        if key in self.cache:
            return self.cache[key], "cache"
        e = self.reg.get(url, "ValueSet") if self.reg else None
        if not e:
            why = self.reg.why(url) if self.reg else None
            return None, why[1] if why else "the ValueSet cannot be expanded here"
        if self.offline:
            return None, "offline, not asked from the server yet"
        try:
            ok = self.reg.validate_code(e, system, code)
        except Exception as ex:  # SyncError: unreachable, no sign-in
            return None, f"$validate-code: {ex}"
        self.cache[key], self.dirty = ok, True
        return ok, "$validate-code"

    def save(self):
        if self.dirty and self.cache_path:
            Path(self.cache_path).parent.mkdir(parents=True, exist_ok=True)
            Path(self.cache_path).write_text(json.dumps(self.cache, indent=1, sort_keys=True) + "\n",
                                             encoding="utf-8", newline="\n")


# ---------------------------------------------------------------------------
# Fragment CodeSystems (FSH) for the NZa code systems
# ---------------------------------------------------------------------------
def _q(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def gen_fragments(sources, used, header):
    """FSH with one fragment of each used NZa CodeSystem: the codes in use, as converted."""
    L = [f"// {header}", "",
         "// " + "=" * 69,
         "// Code systems maintained by the NZa (dbc-pakket), as far as the definitions use them.",
         "// content = fragment: the complete CodeSystem is converted from the pinned NZa file",
         "// (nza-tables.yaml) by _syncDefinitions.py fetch.",
         "// " + "=" * 69, ""]
    for system in sorted(used):
        cs = sources[system].cs
        L += [f"CodeSystem: {cs['name']}", f"Id: {cs['id']}",
              f"Title: {_q(cs['title'] + ', fragment')}",
              f"Description: {_q(cs['description'] + ' Alleen de codes die de definities gebruiken.')}",
              f"* ^url = {_q(cs['url'])}",
              f"* ^version = {_q(cs['version'])}",
              f"* ^status = #{cs['status']}",
              "* ^experimental = false",
              f"* ^publisher = {_q(cs['publisher'])}",
              "* ^caseSensitive = true",
              "* ^content = #fragment",
              f"* ^count = {len(used[system])}"]
        for i, p in enumerate(cs.get("property", [])):
            L += [f"* ^property[{i}].code = #{p['code']}", f"* ^property[{i}].uri = {_q(p['uri'])}",
                  f"* ^property[{i}].description = {_q(p['description'])}", f"* ^property[{i}].type = #{p['type']}"]
        for code in sorted(used[system]):
            c = sources[system].concepts[code]
            L.append(f"* #{code} {_q(c['display'])}")
            for i, d in enumerate(c.get("designation", [])):
                L += [f"* #{code} ^designation[{i}].use.display = {_q(d['use']['display'])}",
                      f"* #{code} ^designation[{i}].value = {_q(d['value'])}"]
            for i, p in enumerate(c.get("property", [])):
                key = next(k for k in p if k.startswith("value"))
                val = f"#{p[key]}" if key == "valueCode" else _q(p[key])
                L += [f"* #{code} ^property[{i}].code = #{p['code']}", f"* #{code} ^property[{i}].{key} = {val}"]
        L.append("")
    return "\n".join(L)
