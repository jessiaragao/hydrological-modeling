import os
import sys
import time
import zipfile
from pathlib import Path
import pymupdf as fitz
from markitdown import MarkItDown
from openai import OpenAI

# 1. Configuração da API NVIDIA NIM
client = OpenAI(
    base_url="https://integrate.api.nvidia.com/v1",
    api_key=os.environ.get("5523bdc1-dfa3-404d-9aae-c834bd9a2800", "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"),
    max_retries=5,
)

# 2. Instâncias do MarkItDown (com Visão e só Texto)
PROMPT_VISAO = (
    "Extraia o conteúdo desta página ou imagem em português e formate em Markdown limpo. "
    "1) Transcreva todo o texto removendo hifens de quebra de linha e cabeçalhos repetitivos. "
    "2) Descreva objetivamente o que cada fotografia, gráfico ou ilustração demonstra tecnicamente. "
    "3) Se houver tabelas (mesmo rotacionadas), reconstrua-as perfeitamente em Markdown."
)

md_visao = MarkItDown(
    enable_plugins=True,
    llm_client=client,
    llm_model="nvidia/nemotron-3.5-super-vl-120b-a12b",
    llm_prompt=PROMPT_VISAO,
)

md_texto = MarkItDown(enable_plugins=True)


def processar_pdf(caminho_pdf: Path, caminho_saida: Path):
    doc = fitz.open(caminho_pdf)
    with open(caminho_saida, "w", encoding="utf-8") as f:
        f.write(f"# {caminho_pdf.stem}\n\n")

    for idx, pagina in enumerate(doc, start=1):
        imagens = pagina.get_images()
        if len(imagens) > 0:
            print(f"  [Pág. {idx}/{len(doc)}] {len(imagens)} imagem(ns) -> Visão NVIDIA...")
            pix = pagina.get_pixmap(dpi=150)
            img_temp = Path(f"temp_{caminho_pdf.stem}_pag_{idx}.png")
            pix.save(img_temp)
            try:
                conteudo = md_visao.convert(str(img_temp)).markdown
            finally:
                if img_temp.exists():
                    img_temp.unlink()
            time.sleep(2)  # Mantém abaixo do limite de 40 RPM da NVIDIA
        else:
            print(f"  [Pág. {idx}/{len(doc)}] Apenas texto -> Extração direta...")
            conteudo = pagina.get_text("text")

        with open(caminho_saida, "a", encoding="utf-8") as f:
            f.write(f"\n\n<!-- Página {idx} -->\n\n{conteudo}\n\n---")


def processar_docx(caminho_docx: Path, caminho_saida: Path):
    print("  Extraindo texto do Word...")
    texto_base = md_texto.convert(str(caminho_docx)).markdown
    descricoes_imagens = []

    # Um arquivo .docx é um ZIP; as imagens ficam dentro de word/media/
    with zipfile.ZipFile(caminho_docx, "r") as z:
        midias = [
            m for m in z.namelist()
            if m.startswith("word/media/") and m.lower().endswith((".png", ".jpg", ".jpeg", ".webp"))
        ]
        for idx, midia in enumerate(midias, start=1):
            print(f"  [Imagem {idx}/{len(midias)}] {Path(midia).name} -> Visão NVIDIA...")
            ext = Path(midia).suffix
            img_temp = Path(f"temp_{caminho_docx.stem}_img_{idx}{ext}")
            with open(img_temp, "wb") as f_img:
                f_img.write(z.read(midia))
            try:
                desc = md_visao.convert(str(img_temp)).markdown
                descricoes_imagens.append(f"### Imagem {idx} ({Path(midia).name})\n\n{desc}")
            finally:
                if img_temp.exists():
                    img_temp.unlink()
            time.sleep(2)

    with open(caminho_saida, "w", encoding="utf-8") as f:
        f.write(texto_base)
        if descricoes_imagens:
            f.write("\n\n---\n\n## Descrição das Imagens do Documento\n\n")
            f.write("\n\n".join(descricoes_imagens))


def converter_arquivo(caminho_str: str):
    caminho = Path(caminho_str)
    if not caminho.exists():
        print(f"Erro: Arquivo ou pasta não encontrado: {caminho}")
        return

    # Se passar uma pasta, converte todos os arquivos suportados dentro dela
    if caminho.is_dir():
        extensoes = {".pdf", ".docx", ".pptx", ".png", ".jpg", ".jpeg", ".webp"}
        arquivos = [p for p in caminho.iterdir() if p.suffix.lower() in extensoes]
        print(f"Encontrados {len(arquivos)} arquivo(s) na pasta '{caminho.name}'.")
        for arq in arquivos:
            converter_arquivo(str(arq))
        return

    ext = caminho.suffix.lower()
    saida_md = caminho.with_suffix(".md")
    print(f"\nProcessando: {caminho.name} -> {saida_md.name}")

    if ext == ".pdf":
        processar_pdf(caminho, saida_md)
    elif ext == ".docx":
        processar_docx(caminho, saida_md)
    else:
        # Imagens avulsas, PPTX, etc.
        res = md_visao.convert(str(caminho))
        with open(saida_md, "w", encoding="utf-8") as f:
            f.write(res.markdown)
        time.sleep(2)

    print(f"Concluído! Salvo em: {saida_md.resolve()}")


if __name__ == "__main__":
    if len(sys.argv) > 1:
        # Uso via argumento no terminal: python converter.py "caminho/arquivo.pdf"
        converter_arquivo(sys.argv[1])
    else:
        # Uso interativo caso rode apenas: python converter.py
        alvo = input("Arraste o arquivo (PDF, DOCX, imagem) ou pasta aqui e pressione Enter: ").strip('"')
        converter_arquivo(alvo)