"""Logo de MODsemLab (sistema visual de la suite): Z (ámbar) actúa sobre la flecha
X -> Y (azules), el diagrama clásico de moderación; los círculos son constructos.
EN: module icon, jamovi ribbon icon and light/dark logos.
Run: python3 docs/logo/build_logo.py (writes here and in jamovi/icons/)"""
import math
from pathlib import Path
OUT = Path(__file__).resolve().parent
ICONS = OUT.parent.parent / "jamovi" / "icons"
BLUE, AMBER, GREY = "#6B9DE8", "#E6AC40", "#9F9F9F"
FONT = "Segoe UI, Helvetica Neue, Arial, sans-serif"
TAG = "Latent interactions in SEM for jamovi"
THEMES = {"": dict(fill="#FFFFFF", text="#1F2A44", accent="#4A86E0", tag="#5B6B85"),
          "-dark": dict(fill="#1E2533", text="#E8EDF5", accent="#7FA9EC", tag="#A9B4C7")}

def circ(p, r, sw, col, fill):
    return f'<circle cx="{p[0]:.1f}" cy="{p[1]:.1f}" r="{r:.1f}" fill="{fill}" stroke="{col}" stroke-width="{sw:.1f}"/>\n'
def line(a, b, sw, col=GREY):
    return f'<line x1="{a[0]:.1f}" y1="{a[1]:.1f}" x2="{b[0]:.1f}" y2="{b[1]:.1f}" stroke="{col}" stroke-width="{sw:.1f}" stroke-linecap="round"/>\n'
def arrow(a, b, sw, h):
    """Flecha gris de a a b (b es la punta)."""
    L = math.dist(a, b); ux, uy = (b[0]-a[0])/L, (b[1]-a[1])/L
    bx, by, w = b[0]-ux*h, b[1]-uy*h, h*.62
    pts = f"{b[0]:.1f},{b[1]:.1f} {bx-uy*w:.1f},{by+ux*w:.1f} {bx+uy*w:.1f},{by-ux*w:.1f}"
    return line(a, (bx, by), sw) + f'<polygon points="{pts}" fill="{GREY}" stroke="{GREY}" stroke-width="{sw*.5:.1f}" stroke-linejoin="round"/>\n'

# El símbolo se dibuja en la caja x0..x1, y0..y1 (borde exterior del trazo).
def ruta(x0, y0, x1, y1, r, sw, sl, h, fill):
    """Z (ámbar) actua sobre la flecha X -> Y (azules): diagrama clasico de moderacion."""
    e = r + sw/2; X, Y, Z = (x0+e, y1-e), (x1-e, y1-e), ((x0+x1)/2 - h*.35, y0+e)
    return (arrow((X[0]+e, X[1]), (Y[0]-e-sl*.3, Y[1]), sl, h)
            + arrow((Z[0], Z[1]+e), (Z[0], Y[1]-sl*.5-sl*.45), sl, h)
            + circ(X, r, sw, BLUE, fill) + circ(Y, r, sw, BLUE, fill) + circ(Z, r, sw, AMBER, fill))
# x0, y0, x1, y1, radio, trazo del círculo, trazo de la flecha, punta
ICON, RIBBON, LOGO = (22,46,234,212,26,13,11.6,22), (10,2,64,42,5.8,3.4,3,6.4), (88,68,232,178,14.5,10.5,9.4,16)
HEAD = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {0} {1}" width="{0}" height="{1}" role="img" aria-label="MODsemLab">\n  <title>MODsemLab</title>\n'
ind = lambda s: "".join("  "+l+"\n" for l in s.splitlines())

def write(path, s):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(s, encoding="utf-8")

if __name__ == "__main__":
    write(OUT / "modsemlab-icon.svg", HEAD.format(256, 256)
          + '  <rect x="6" y="6" width="244" height="244" rx="52" fill="#F4F7FB" stroke="#D5DEEA" stroke-width="2"/>\n'
          + ind(ruta(*ICON, "#FFFFFF")) + '</svg>\n')
    write(ICONS / "modsemlab.svg", '<svg version="1.1" viewBox="0 0 74 44" xmlns="http://www.w3.org/2000/svg">\n'
          + ruta(*RIBBON, "#FFFFFF") + '</svg>\n')
    for s, t in THEMES.items():
        write(OUT / f"modsemlab-logo{s}.svg", HEAD.format(780, 230) + '  <g transform="translate(-48 0)">\n' + ind(ruta(*LOGO, t["fill"]))
              + f'  <text x="250" y="128" font-family="{FONT}" font-size="86" font-weight="700" textLength="520" lengthAdjust="spacing" fill="{t["text"]}" letter-spacing="-1"><tspan fill="{t["accent"]}">MODsem</tspan>Lab</text>\n'
              + f'  <text x="254" y="172" font-family="{FONT}" font-size="27" fill="{t["tag"]}" textLength="514" lengthAdjust="spacing">{TAG}</text>\n  </g>\n</svg>\n')
