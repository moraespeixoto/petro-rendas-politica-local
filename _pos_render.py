"""Pós-render do site: (1) tira o polyfill que o Quarto injeta de um CDN externo;
(2) dá texto alternativo às figuras sem alt, com o texto da própria legenda.

O MathJax é servido pelo próprio site (assets/mathjax); o polyfill de ES6 não é
necessário em navegadores atuais e mandaria o IP do leitor a terceiros.
"""
import html, os, pathlib, re

saida = pathlib.Path(os.environ.get("QUARTO_PROJECT_OUTPUT_DIR", "docs"))
padrao = re.compile(r'<script src="https://cdnjs\.cloudflare\.com/polyfill/[^"]*"></script>\s*')
figura = re.compile(r"<figure\b.*?</figure>", re.S)
img_sem_alt = re.compile(r"<img\b(?![^>]*\balt=)([^>]*)>")


def texto(fragmento):
    t = html.unescape(re.sub(r"<[^>]+>", " ", fragmento))
    return re.sub(r"\s+", " ", t).strip()


def com_alt(m):
    bloco = m.group(0)
    cap = re.search(r"<figcaption\b[^>]*>(.*?)</figcaption>", bloco, re.S)
    if not cap:
        return bloco
    alt = html.escape(texto(cap.group(1)), quote=True)
    return img_sem_alt.sub(lambda i: f'<img alt="{alt}"{i.group(1)}>', bloco)


n_poly = n_alt = sobra = 0
for f in saida.glob("*.html"):
    s = f.read_text(encoding="utf-8")
    t, k = padrao.subn("", s)
    n_poly += k
    antes = len(img_sem_alt.findall(t))
    t = figura.sub(com_alt, t)
    depois = len(img_sem_alt.findall(t))
    n_alt += antes - depois
    sobra += depois
    if t != s:
        f.write_text(t, encoding="utf-8")
print(f"pos_render: {n_poly} polyfill(s) removido(s); {n_alt} alt(s) da legenda; {sobra} img sem alt")
