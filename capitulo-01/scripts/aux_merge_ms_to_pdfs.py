import os
import re
from pathlib import Path
from pypdf import PdfWriter
import win32com.client
import shutil
import csv
from pathlib import Path
from reportlab.lib.pagesizes import A4, landscape
from reportlab.lib import colors
from reportlab.lib.units import mm
from reportlab.platypus import SimpleDocTemplate, Table, TableStyle

# ==========================
# CONFIGURAÇÃO
# ==========================

BASE_DIR = Path(r"G:\My Drive\PHD\05-Projetos\260319-Gabi-RevSist\papers\papers-selected")
MS_DIR = BASE_DIR / "ms"
MERGE_DIR = BASE_DIR / "merge"

MERGE_DIR.mkdir(exist_ok=True)

# ==========================
# CONVERTER DOC/DOCX/CSV -> PDF
# ==========================

def csv_to_pdf(csv_file: Path, pdf_file: Path):
    with open(csv_file, newline="", encoding="utf-8-sig") as f:
        reader = csv.reader(f)
        data = list(reader)

    if not data:
        return

    doc = SimpleDocTemplate(
        str(pdf_file),
        pagesize=landscape(A4),
        leftMargin=15 * mm,
        rightMargin=15 * mm,
        topMargin=15 * mm,
        bottomMargin=15 * mm,
    )

    table = Table(data, repeatRows=1)  # repete o cabecalho em cada pagina

    style = TableStyle([
        # cabecalho
        ("BACKGROUND", (0, 0), (-1, 0), colors.HexColor("#2c3e50")),
        ("TEXTCOLOR", (0, 0), (-1, 0), colors.white),
        ("FONTNAME", (0, 0), (-1, 0), "Helvetica-Bold"),
        ("FONTSIZE", (0, 0), (-1, 0), 8),

        # corpo
        ("FONTNAME", (0, 1), (-1, -1), "Helvetica"),
        ("FONTSIZE", (0, 1), (-1, -1), 7),

        # zebra striping
        ("ROWBACKGROUNDS", (0, 1), (-1, -1), [colors.white, colors.HexColor("#f2f2f2")]),

        # grade
        ("GRID", (0, 0), (-1, -1), 0.5, colors.HexColor("#999999")),

        # alinhamento
        ("ALIGN", (0, 0), (-1, -1), "CENTER"),
        ("VALIGN", (0, 0), (-1, -1), "MIDDLE"),

        # padding
        ("TOPPADDING", (0, 0), (-1, -1), 4),
        ("BOTTOMPADDING", (0, 0), (-1, -1), 4),
    ])

    table.setStyle(style)
    doc.build([table])


word = win32com.client.Dispatch("Word.Application")
word.Visible = False

try:
    for file in MS_DIR.iterdir():

        # --- Word (.doc / .docx) ---
        if file.suffix.lower() in [".doc", ".docx"]:
            pdf_file = file.with_suffix(".pdf")
            if not pdf_file.exists() or file.stat().st_mtime > pdf_file.stat().st_mtime:
                print(f"Convertendo: {file.name}")
                try:
                    doc = word.Documents.Open(str(file.resolve()))
                    doc.SaveAs(str(pdf_file.resolve()), FileFormat=17)
                    doc.Close()
                except Exception as e:
                    print(f"  Erro ao converter {file.name}: {e}")

        # --- CSV ---
        elif file.suffix.lower() == ".csv":
            pdf_file = file.with_suffix(".pdf")
            if not pdf_file.exists() or file.stat().st_mtime > pdf_file.stat().st_mtime:
                print(f"Convertendo CSV: {file.name}")
                try:
                    csv_to_pdf(file, pdf_file)
                except Exception as e:
                    print(f"  Erro ao converter {file.name}: {e}")
finally:
    word.Quit()

# ==========================
# IDENTIFICAR SUPLEMENTARES
# ==========================

supp_files = {}

for file in MS_DIR.glob("*.pdf"):

    stem = file.stem

    m = re.match(r"^(.+?)-ms(?:-(\d+))?$", stem)

    if m:

        article_id = m.group(1)

        order = m.group(2)
        order = int(order) if order else 1

        supp_files.setdefault(article_id, []).append((order, file))

# ordenar suplementares
for article_id in supp_files:
    supp_files[article_id].sort(key=lambda x: x[0])

# ==========================
# MESCLAR
# ==========================

for main_pdf in sorted(BASE_DIR.glob("*.pdf")):

    article_id = main_pdf.stem
    output_pdf = MERGE_DIR / f"{article_id}.pdf"

    source_files = [main_pdf]

    if article_id in supp_files:
        source_files.extend(
            supp_pdf
            for _, supp_pdf in supp_files[article_id]
        )

    # verifica se precisa atualizar
    if output_pdf.exists():

        merge_time = output_pdf.stat().st_mtime

        newest_source = max(
            f.stat().st_mtime
            for f in source_files
        )

        if merge_time >= newest_source:
            print(f"Pulando (atualizado): {article_id}")
            continue

    # sem suplementares -> apenas copia
    if len(source_files) == 1:

        print(f"Copiando: {article_id}")

        shutil.copy2(main_pdf, output_pdf)

    # com suplementares -> faz merge
    else:
        print(f"Mesclando: {article_id}")
    
        try:
            writer = PdfWriter()

            for f in source_files:
                writer.append(str(f))

            with open(output_pdf, "wb") as f_out:
                writer.write(f_out)

            writer.close()
        except Exception as e:
            print(f"  Erro ao mesclar {article_id}: {e}")
            
print("\nConcluído!")
print(f"Arquivos gerados em:\n{MERGE_DIR}")