import os
import re
import glob
import unicodedata
import pandas as pd
import pdfplumber
from rapidfuzz import process, fuzz

static_dir = r"\\siprsto06p.delta.europa.eu\ECOFIN\FinFlows\githubrepo\data\static"
pdf_dir = os.path.join(static_dir, "bdi_partecipanti")
out_path = os.path.join(static_dir, "bdi_partecipanti_S121.xlsx")

categorie = ["banche", "assicurazioni", "fondi_pensione", "fondazioni", "enti_previdenza"]
soglia_match = 96

# ---------------------------------------------------------------- lettura PDF

quota_re = re.compile(r"^\d{1,3}([.,]\d{3})*$")
ordinal_re = re.compile(r"^[0-9sSoOlIu!.]{1,4}$")
numish_re = re.compile(r"^[0-9.,\-SsOolI!]+$")
ocr_digits = str.maketrans({"S": "5", "s": "5", "O": "0", "o": "0", "l": "1", "I": "1", "!": "1"})
header_re = re.compile(
    r"camera dei deputati|legislatura|allegato|servizio segreteria|divisione rapporti|"
    r"ente partecipante|partecipanti al capitale|pagina bianca|eurosist|rosiste|s l s t e",
    re.IGNORECASE,
)


def is_junk(tok):
    return not re.search(r"[A-Za-z0-9À-ÿ]{2}", tok) and not re.fullmatch(r"\d", tok)


def parse_pdf(pdf_path):
    with pdfplumber.open(pdf_path) as pdf:
        lines = []
        for page in pdf.pages:
            for ln in page.extract_text_lines(layout=False, strip=True, return_chars=False):
                lines.append(ln["text"])

    start = next((i for i, t in enumerate(lines) if re.search(r"ENTE PARTECIPANTE", t)), None)
    if start is None:
        return pd.DataFrame(columns=["nome_ocr", "quote"]), [], "tabella non trovata (PDF senza testo?)"
    end = next((i for i, t in enumerate(lines) if i > start and t.strip() == "300.000"), len(lines))
    body = lines[start + 1 : end]

    parsed = []
    for t in body:
        toks = t.split()
        while toks and is_junk(toks[0]):
            toks.pop(0)
        while toks and is_junk(toks[-1]):
            toks.pop()
        if not toks or header_re.search(t):
            parsed.append(("skip", t))
            continue
        has_alpha = any(re.search(r"[A-Za-zÀ-ÿ]{2,}", k) for k in toks)
        k = len(toks)
        while k > 0:
            tok = toks[k - 1]
            if re.fullmatch(r"[0-9.,\-]+", tok) or (numish_re.match(tok) and re.search(r"\d", tok)):
                k -= 1
            elif k == len(toks) and re.fullmatch(r"[SsOolI!]{1,3}", tok) and tok.translate(ocr_digits).endswith("0"):
                k -= 1
            else:
                break
        tail = "".join(toks[k:]).translate(ocr_digits).replace("-", "").strip(".,;:")
        if not quota_re.match(tail):
            k = len(toks) - 1
            tail = toks[-1].rstrip(".,;:")
        if quota_re.match(tail) and has_alpha and k > 0:
            name_toks = toks[:k]
            if len(name_toks) > 1 and ordinal_re.match(name_toks[0]):
                name_toks = name_toks[1:]
            parsed.append(("row", " ".join(name_toks), int(re.sub(r"[.,]", "", tail)), t))
        elif len(toks) <= 2 and not has_alpha and quota_re.match(toks[-1].translate(ocr_digits)):
            parsed.append(("wrap", None, int(re.sub(r"[.,]", "", toks[-1].translate(ocr_digits))), t))
        elif has_alpha:
            parsed.append(("text", t))
        else:
            parsed.append(("skip", t))

    rows, used = [], set()
    for i, p in enumerate(parsed):
        if p[0] == "row":
            rows.append((p[1], p[2]))
            used.add(i)
        elif p[0] == "wrap":
            prev = i - 1 if i > 0 and parsed[i - 1][0] == "text" else None
            nxt = i + 1 if i + 1 < len(parsed) and parsed[i + 1][0] == "text" else None
            parts = [parsed[j][1] for j in [prev, nxt] if j is not None]
            if parts:
                name_toks = " ".join(parts).split()
                if len(name_toks) > 1 and ordinal_re.match(name_toks[0]):
                    name_toks = name_toks[1:]
                rows.append((" ".join(name_toks), p[2]))
                used.update(j for j in [i, prev, nxt] if j is not None)
    scarti = [parsed[i][-1] for i in range(len(parsed)) if i not in used and parsed[i][0] != "skip"]
    return pd.DataFrame(rows, columns=["nome_ocr", "quote"]), scarti, ""


# ---------------------------------------------------------------- normalizzazione nomi


def norm(s):
    s = unicodedata.normalize("NFKD", str(s)).encode("ascii", "ignore").decode()
    s = s.lower()
    s = re.sub(r"\bs\.?\s*p\.?\s*a\.?\b", "spa", s)
    s = re.sub(r"\bs\.?\s*c\.?\s*(p\.?\s*a\.?)?\b", "sc", s)
    s = re.sub(r"\bsoc\.?\s*coop\.?\b", "sc", s)
    s = re.sub(r"\bs\.e\.\b", "sc", s)
    s = re.sub(r"\b(in|,)\s*(lca|l\.c\.a\.|a\.s\.|i\.e\.a\.)\b", "", s)
    s = re.sub(r"[^a-z0-9]+", "", s)
    return s


def categoria_proposta(name):
    n = name.lower()
    if re.search(r"previdenza|inail|infortuni|assistenza forense|cnpadc|inarcassa|enpam|enpaia|enpap|fasc", n) and not re.search(r"fondo pensione|fondo previdenziale|cassa previdenza integrativa", n):
        return "enti_previdenza"
    if re.search(r"fondo pensione|fondo previdenziale|cassa previdenza integrativa|fopdire|fondo nazionale per il personale", n):
        return "fondi_pensione"
    if re.search(r"fondazione|compagnia di san paolo", n):
        return "fondazioni"
    if re.search(r"assicura|vita\b|generali italia|allianz|aviva|reale mutua|eurovita|cronos|unipol", n):
        return "assicurazioni"
    return "banche"


# ---------------------------------------------------------------- estrazione di tutti gli anni

frames, checks, scarti_all = [], [], []
for pdf_path in sorted(glob.glob(os.path.join(pdf_dir, "bdi_*.pdf"))):
    year = int(re.search(r"bdi_(\d{4})", os.path.basename(pdf_path)).group(1))
    df, scarti, note = parse_pdf(pdf_path)
    df.insert(0, "year", year)
    frames.append(df)
    scarti_all += [{"year": year, "riga": s} for s in scarti]
    checks.append({"year": year, "file": os.path.basename(pdf_path), "n_partecipanti": len(df),
                   "somma_quote": int(df["quote"].sum()) if len(df) else 0,
                   "ok": bool(len(df)) and int(df["quote"].sum()) == 300000, "nota": note})
part = pd.concat(frames, ignore_index=True)
part["nome_norm"] = part["nome_ocr"].map(norm)

# ---------------------------------------------------------------- mapping: esistente o proposto

if os.path.exists(out_path) and "mapping" in pd.ExcelFile(out_path).sheet_names:
    mapping = pd.read_excel(out_path, sheet_name="mapping")
else:
    mapping = pd.DataFrame(columns=["nome_riferimento", "categoria", "note"])
mapping["categoria"] = mapping["categoria"].fillna("")
mapping["ref_norm"] = mapping["nome_riferimento"].map(norm)

ref_names, ref_norms = list(mapping["nome_riferimento"]), list(mapping["ref_norm"])
nuovi = []
for name, n in zip(part["nome_ocr"], part["nome_norm"]):
    if n in ref_norms:
        continue
    hit = process.extractOne(n, ref_norms, scorer=fuzz.ratio, score_cutoff=soglia_match) if ref_norms else None
    if hit is None:
        ref_names.append(name)
        ref_norms.append(n)
        nuovi.append({"nome_riferimento": name, "categoria": categoria_proposta(name), "note": "proposta automatica"})
if nuovi:
    mapping = pd.concat([mapping.drop(columns="ref_norm"), pd.DataFrame(nuovi)], ignore_index=True)
    mapping["ref_norm"] = mapping["nome_riferimento"].map(norm)

# ---------------------------------------------------------------- match di ogni riga al riferimento

ref_norms = list(mapping["ref_norm"])
match_idx, match_score = [], []
for n in part["nome_norm"]:
    hit = process.extractOne(n, ref_norms, scorer=fuzz.ratio)
    match_idx.append(hit[2])
    match_score.append(round(hit[1], 1))
part["nome_riferimento"] = mapping["nome_riferimento"].values[match_idx]
part["categoria"] = mapping["categoria"].values[match_idx]
part["score"] = match_score
part.loc[part["score"] < soglia_match, ["categoria"]] = ""
part["pct"] = part["quote"] / part.groupby("year")["quote"].transform("sum") * 100
part = part[["year", "nome_ocr", "quote", "pct", "nome_riferimento", "score", "categoria"]]

# ---------------------------------------------------------------- shares per anno

sh = part.assign(cat=part["categoria"].replace("", "non_classificato"))
shares = sh.pivot_table(index="year", columns="cat", values="pct", aggfunc="sum", fill_value=0.0)
for c in categorie + ["non_classificato"]:
    if c not in shares.columns:
        shares[c] = 0.0
shares = shares[categorie + ["non_classificato"]].reset_index()
shares = shares[shares[categorie + ["non_classificato"]].sum(axis=1) > 0]

# ---------------------------------------------------------------- scrittura

with pd.ExcelWriter(out_path, engine="openpyxl") as xw:
    shares.to_excel(xw, sheet_name="shares", index=False)
    part.to_excel(xw, sheet_name="partecipanti", index=False)
    mapping.drop(columns="ref_norm").to_excel(xw, sheet_name="mapping", index=False)
    pd.DataFrame(checks).to_excel(xw, sheet_name="checks", index=False)
    pd.DataFrame(scarti_all, columns=["year", "riga"]).to_excel(xw, sheet_name="scarti", index=False)
