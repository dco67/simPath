#!/usr/bin/env python3
"""Vérifier les fichiers et ancres des liens internes du livre HTML reconstruit.

Usage, depuis la racine de simPath : python revision/verifier-html.py
Ne vérifie ni la disponibilité des sites externes ni toute l'accessibilité.
"""
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urlsplit
import json
import sys


class Page(HTMLParser):
    def __init__(self, path):
        super().__init__(convert_charrefs=True)
        self.path, self.ids, self.links = path, set(), []
        self.feed(path.read_text(encoding="utf-8"))

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if attrs.get("id"):
            self.ids.add(attrs["id"])
        if tag == "a" and attrs.get("name"):
            self.ids.add(attrs["name"])
        for key in ("href", "src"):
            if attrs.get(key):
                self.links.append((tag, attrs[key]))


root = Path(__file__).resolve().parents[1]
book = root / "Manuel" / "_book"
files = sorted(book.rglob("*.html"))
if len(files) < 22:
    raise SystemExit(f"Livre incomplet : {len(files)} fichiers HTML; 22 attendus au minimum.")
pages = {p.resolve(): Page(p) for p in files}
errors, checked, fragments = [], 0, 0
for path, page in pages.items():
    for tag, href in page.links:
        url = urlsplit(href)
        if url.scheme or url.netloc or href.startswith("/"):
            continue
        target = (path.parent / unquote(url.path)).resolve() if url.path else path
        if target.is_dir():
            target /= "index.html"
        checked += 1
        if not target.is_file():
            errors.append({"page": str(path.relative_to(book)), "lien": href, "erreur": "fichier absent"})
        elif url.fragment and target in pages:
            fragments += 1
            if unquote(url.fragment) not in pages[target].ids:
                errors.append({"page": str(path.relative_to(book)), "lien": href, "erreur": "ancre absente"})
result = {"fichiers_html": len(files), "liens_internes": checked,
          "ancres_verifiees": fragments, "erreurs": errors,
          "portee": "Fichiers et ancres HTML internes; aucun test de disponibilité externe."}
print(json.dumps(result, ensure_ascii=False, indent=2))
sys.exit(1 if errors else 0)
