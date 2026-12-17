# python3 scripts/get_vocab.py   (from the folder formalisation/)
# Downloads into vocab/ the vocabularies used by the TBox that are not
# there yet, and checks that each file is valid RDF (rdflib).
# For each vocabulary it tries the listed URLs in order, asking for
# Turtle; a file already in vocab/ is not downloaded again.
# The last column is the IRI of the named graph to use in GraphDB.
import os, sys, urllib.request
from rdflib import Graph

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
VOCAB = os.path.join(ROOT, "vocab")

VOCABS = [
    # file              URLs to try                                         named graph
    ("ssn.ttl",         ["https://www.w3.org/ns/ssn/"],                     "http://www.w3.org/ns/ssn/"),
    ("ssn-system.ttl",  ["https://www.w3.org/ns/ssn/systems/"],             "http://www.w3.org/ns/ssn/systems/"),
    ("ssn-ext.ttl",     ["https://www.w3.org/ns/ssn/ext"],                  "http://www.w3.org/ns/ssn/ext"),
    ("p-plan.ttl",      ["http://purl.org/net/p-plan",
                         "http://vocab.linkeddata.es/p-plan/p-plan.owl"],   "http://purl.org/net/p-plan"),
    ("dcat.ttl",        ["https://www.w3.org/ns/dcat.ttl"],                 "http://www.w3.org/ns/dcat"),
    ("csvw.ttl",        ["https://www.w3.org/ns/csvw.ttl"],                 "http://www.w3.org/ns/csvw"),
]

ACCEPT = "text/turtle, application/rdf+xml;q=0.8, */*;q=0.1"


def fetch(url):
    req = urllib.request.Request(url, headers={"Accept": ACCEPT, "User-Agent": "rdflib-get-vocab"})
    with urllib.request.urlopen(req, timeout=60) as r:
        return r.read()


def parse(data):
    for fmt in ("turtle", "xml"):
        g = Graph()
        try:
            g.parse(data=data, format=fmt)
            return g, fmt
        except Exception:
            pass
    return None, None


os.makedirs(VOCAB, exist_ok=True)
ok = True
for name, urls, graph_iri in VOCABS:
    path = os.path.join(VOCAB, name)
    if os.path.exists(path):
        g, fmt = parse(open(path, "rb").read())
        status = f"already there, {len(g)} triples" if g else "already there, NOT valid RDF"
        print(f"{name:<16} {status:<34} named graph: {graph_iri}")
        continue
    done = False
    for url in urls:
        try:
            data = fetch(url)
        except Exception as e:
            print(f"{name:<16} {url}: download failed ({e})")
            continue
        g, fmt = parse(data)
        if g is None:
            print(f"{name:<16} {url}: not RDF, trying the next URL")
            continue
        # always store as Turtle, whatever was received
        g.serialize(path, format="turtle")
        print(f"{name:<16} {len(g):>6} triples ({fmt} from {url})   named graph: {graph_iri}")
        done = True
        break
    if not done:
        ok = False
        print(f"{name:<16} NOT DOWNLOADED")
sys.exit(0 if ok else 1)
