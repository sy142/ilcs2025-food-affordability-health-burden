import json, sys, csv, itertools
src, dst, indirme = sys.argv[1], sys.argv[2], sys.argv[3]
d = json.load(open(src, encoding="utf-8"))
ids, size = d["id"], d["size"]
dims = []
for k in ids:
    cat = d["dimension"][k]["category"]
    idx = cat["index"]
    order = sorted(idx, key=lambda c: idx[c]) if isinstance(idx, dict) else idx
    dims.append([(c, cat["label"][c]) for c in order])
val, st = d.get("value", {}), d.get("status", {})
with open(dst, "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f)
    w.writerow(ids + [k + "_label" for k in ids] + ["value", "status", "table", "updated", "downloaded"])
    for n, combo in enumerate(itertools.product(*dims)):
        v = val.get(str(n)) if isinstance(val, dict) else val[n]
        s = st.get(str(n), "") if isinstance(st, dict) else ""
        if v is None and not s:
            continue
        w.writerow([c[0] for c in combo] + [c[1] for c in combo] + ["" if v is None else v, s, src.split("_TR")[0], d.get("updated", ""), indirme])
print(dst, d["label"], d.get("updated"))
