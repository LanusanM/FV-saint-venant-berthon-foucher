"""Trace la surface libre h+z avec le fond z, et le débit hu
(lac au repos, écoulements sur la bosse du §6.2, Fig. 6 et 8).

Usage (depuis la racine du repo) :
    python3 plot/trace_surface.py resultats/final.dat [autres fichiers ...]
    python3 plot/trace_surface.py a.dat b.dat --sans-affichage   (enregistre sans ouvrir la fenêtre)
Plusieurs fichiers : par exemple ordre 1 et MUSCL. Le fond est pris dans le premier.
Colonnes des fichiers : x, h, u, h+z, z (ligne d'en-tête commençant par #).
L'image est enregistrée à côté du premier fichier : <premier fichier>_surface.png
"""
import sys
from pathlib import Path
import numpy as np
import matplotlib.pyplot as plt

afficher = "--sans-affichage" not in sys.argv
fichiers = [f for f in sys.argv[1:] if not f.startswith("--")]
if not fichiers:
    sys.exit(__doc__)

fig, (ax_H, ax_q) = plt.subplots(2, 1, sharex=True, figsize=(9, 6.5))

for k, nom in enumerate(fichiers):
    x, h, u, H, z = np.loadtxt(nom, unpack=True)
    if k == 0:   # fond (le même dans tous les fichiers) : tracé une seule fois
        ax_H.fill_between(x, 0.0, z, color="0.75", label="fond z")
    legende = Path(nom).stem
    ax_H.plot(x, H, linewidth=1.8, label=legende)
    ax_q.plot(x, h * u, linewidth=1.8, label=legende)   # débit hu (constant si stationnaire)

ax_H.set_ylabel("h + z (m)")
ax_H.set_ylim(bottom=0.0)
ax_q.set_ylabel("hu (m²/s)")
ax_q.set_xlabel("x (m)")
ax_q.ticklabel_format(useOffset=False)                   # évite l'affichage « +4.42 » sur l'axe
for ax in (ax_H, ax_q):
    ax.grid(True, alpha=0.3)
    ax.legend(loc="best")

fig.suptitle("Saint-Venant 1D avec topographie")
fig.tight_layout()
sortie = str(Path(fichiers[0]).with_suffix("")) + "_surface.png"
fig.savefig(sortie, dpi=150)
print("Figure enregistrée :", sortie)
if afficher:
    plt.show()
