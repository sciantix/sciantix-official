# Compare two TriG files as RDF datasets with Oxigraph (pyoxigraph), which is
# much faster than rdflib on files of this size.
#
# Two checks:
#   A. fast, any pyoxigraph version: per graph, the quads without blank nodes
#      must be the same set, and the number of quads with blank nodes must be
#      the same;
#   B. exact, pyoxigraph >= 0.4: both datasets are canonicalised (blank nodes
#      relabelled in a deterministic way) and compared quad by quad.
#
# Usage:
#   python3 compare_trig_ox.py OLD.trig NEW.trig
import sys
from collections import Counter, defaultdict
import pyoxigraph as ox

old_path, new_path = sys.argv[1], sys.argv[2]
print("pyoxigraph", getattr(ox, "__version__", "?"))


def read(path):
    if hasattr(ox, "RdfFormat"):                      # 0.4 and later
        return list(ox.parse(path=path, format=ox.RdfFormat.TRIG))
    return list(ox.parse(path, "application/trig"))   # 0.3


def has_bnode(q):
    return any(isinstance(t, ox.BlankNode) for t in (q.subject, q.object, q.graph_name))


def summary(quads):
    plain, nb = defaultdict(set), Counter()
    for q in quads:
        g = str(q.graph_name)
        if has_bnode(q):
            nb[g] += 1
        else:
            plain[g].add(str(q))
    return plain, nb


old_q, new_q = read(old_path), read(new_path)
print(f"quads: old {len(old_q)}, new {len(new_q)}")

# ---- A. fast check -----------------------------------------------------------
p_old, b_old = summary(old_q)
p_new, b_new = summary(new_q)
ok_a = True
print(f"\nA. {'graph':<55} {'old':>7} {'new':>7} {'bn old':>7} {'bn new':>7}  result")
for g in sorted(set(p_old) | set(p_new) | set(b_old) | set(b_new)):
    a, b = p_old.get(g, set()), p_new.get(g, set())
    same = a == b and b_old[g] == b_new[g]
    ok_a &= same
    print(f"   {g[:55]:<55} {len(a):>7} {len(b):>7} {b_old[g]:>7} {b_new[g]:>7}  {'same' if same else 'DIFFERENT'}")
    if a != b:
        for label, part in (("only in OLD", sorted(a - b)), ("only in NEW", sorted(b - a))):
            print(f"      {label}: {len(part)}; first 5:")
            for line in part[:5]:
                print("        ", line)
print("   A:", "same (blank-node quads compared by count only)" if ok_a else "DIFFERENT")

# ---- B. exact check -------------------------------------------------------------
if hasattr(ox, "Dataset") and hasattr(ox, "CanonicalizationAlgorithm"):
    d_old, d_new = ox.Dataset(old_q), ox.Dataset(new_q)
    d_old.canonicalize(ox.CanonicalizationAlgorithm.UNSTABLE)
    d_new.canonicalize(ox.CanonicalizationAlgorithm.UNSTABLE)
    s_old, s_new = {str(q) for q in d_old}, {str(q) for q in d_new}
    ok_b = s_old == s_new
    print(f"\nB. canonical datasets: old {len(s_old)}, new {len(s_new)} quads ->",
          "identical" if ok_b else f"DIFFERENT ({len(s_old - s_new)} only in old, {len(s_new - s_old)} only in new)")
else:
    ok_b = None
    print("\nB. not run: this pyoxigraph has no Dataset.canonicalize (needs >= 0.4)")

print("\nRESULT:", "same dataset" if ok_a and ok_b is not False else "datasets differ")
