"""Final settlements quoted in EIA's Natural Gas Weekly Update, from June 2001.

One-off script, not part of the pipeline. Reads the updates published in the
ten days after each expiry and writes the prices they quote to
data/manual/weekly_update_finals.csv. Notes in its review column are kept.

    python3 tools/weekly_update_finals.py   (from the project root)
"""
import csv, datetime as dt, html, os, re, time, urllib.request

BASE = "https://www.eia.gov/naturalgas/weekly/"
OUT = "data/manual/weekly_update_finals.csv"
MON = ["January", "February", "March", "April", "May", "June", "July",
       "August", "September", "October", "November", "December"]


def get(url):
    req = urllib.request.Request(url, headers={"User-Agent": "Mozilla/5.0"})
    try:
        with urllib.request.urlopen(req, timeout=90) as r:
            return r.read().decode("latin-1")
    except Exception:
        return None


def text_of(page):
    t = re.sub(r"<script.*?</script>|<style.*?</style>", " ", page, flags=re.S)
    t = html.unescape(re.sub(r"<[^>]+>", " ", t))
    return re.sub(r"\s+", " ", t)


def values(t, month):
    mn, ab = MON[month - 1], MON[month - 1][:3]
    out = set()
    row = (rf"\b(?:{mn}|{ab})\.? (?:\d{{4}} )?(?:delivery|Contract|contract)"
           r"((?: (?:\d{1,2}\.\d{2,3}|\d{3,5}|[Ee]xpired|[Hh]oliday|[Cc]losed|NA|--)){1,8})")
    for m in re.finditer(row, t):
        v = m.group(1).split()
        low = [x.lower() for x in v]
        if "expired" in low:
            nums = [x for x in v[:low.index("expired")] if re.fullmatch(r"\d{1,2}\.\d{2,3}", x)]
            if nums:
                out.add(nums[-1])
    for s in re.split(r"(?<=[.])\s+(?=[A-Z(])", t):
        if (len(s) < 500 and re.search(rf"\b({mn}|{ab})\b", s) and
                re.search(r"expir|tenure|final settlement|last day of trading|"
                          r"final day of trading|closing out", s, re.I)):
            for a, b in re.findall(r"\$\s?(\d{1,2}\.\d{2,3})|(?:closing at|at) (\d{1,2}\.\d{3}) per", s):
                out.add(a or b)
    return sorted(out)


def main():
    index = get(BASE + "archivenew_ngwu/") or ""
    listed = {}
    for l in set(re.findall(r"archivenew_ngwu/\d{4}/\d{2}_\d{2}/ngupdate\.asp", index)):
        y, m, d = re.search(r"(\d{4})/(\d{2})_(\d{2})", l).groups()
        listed[dt.date(int(y), int(m), int(d))] = BASE + l

    review = {}
    if os.path.exists(OUT):
        review = {r["delivery"]: r["review"] for r in csv.DictReader(open(OUT))}

    rows = []
    for r in csv.DictReader(open("output/tables/expiry_table.csv")):
        d = dt.date.fromisoformat(r["delivery"])
        if d < dt.date(2001, 6, 1) or r["expiry"] in ("", "NA"):
            continue
        ex = dt.date.fromisoformat(r["expiry"])
        window = [ex + dt.timedelta(i) for i in range(11)]
        if d < dt.date(2011, 11, 1):
            urls = [listed[p] for p in window if p in listed][:2]
        else:
            urls = [f"{BASE}archivenew_ngwu/{p.year}/{p.month:02d}_{p.day:02d}/index.php"
                    for p in window if p.weekday() in (2, 3, 4)]
        found, vals = [], set()
        for u in urls:
            page = get(u)
            time.sleep(0.5)
            if page is None:
                continue
            found.append(u)
            vals.update(values(text_of(page), d.month))
        rows.append([r["delivery"], "|".join(sorted(vals)), " ".join(found),
                     review.get(r["delivery"], "")])

    with open(OUT, "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["delivery", "weekly_update_values", "url", "review"])
        w.writerows(rows)


if __name__ == "__main__":
    main()
