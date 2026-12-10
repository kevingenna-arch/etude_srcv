# -*- coding: utf-8 -*-
"""Compte les signes (espaces compris) d'un PDF compilé, comme la REP les
compte : texte, tableaux et légendes. Les consignes de rédaction (\\afaire)
sont exclues en compilant avec \\afairefalse ; sinon elles sont comptées.

    python compter_signes.py article_rep.pdf
"""
import re
import subprocess
import sys

pdf = sys.argv[1] if len(sys.argv) > 1 else "article_rep.pdf"
texte = subprocess.run(["pdftotext", "-enc", "UTF-8", pdf, "-"], capture_output=True).stdout.decode("utf-8")
pages = texte.split("\f")
total = 0
for i, p in enumerate(pages, 1):
    n = len(re.sub(r"\s+", " ", p).strip())
    if n:
        total += n
        print(f"page {i:2d} : {n:6d}")
print(f"total : {total} signes (plafond REP : 60 000)")
