"""Trace h et u pour un ou plusieurs résultats 1D (rupture de barrage, Fig. 2 et 3).

Usage (depuis la racine du repo) :
    python3 plot/trace_1D.py resultats/final.dat resultats/exacte.dat
    python3 plot/trace_1D.py a.dat b.dat ... --sans-affichage   (enregistre sans ouvrir la fenêtre)
Un fichier dont le nom contient "exact" est tracé en pointillés noirs.
Colonnes des fichiers : x, h, u, h+z, z (ligne d'en-tête commençant par #).
L'image est enregistrée à côté du premier fichier : <premier fichier>_1D.png
"""
import sys
from pathlib import Path
import numpy as np
import matplotlib.pyplot as plt

afficher = "--sans-affichage" not in sys.argv
fichiers = [f for f in sys.argv[1:] if not f.startswith("--")]
if not fichiers:
    sys.exit(__doc__)

fig, (ax_h, ax_u) = plt.subplots(2, 1, sharex=True, figsize=(9, 6.5))

for nom in fichiers:
    x, h, u, H, z = np.loadtxt(nom, unpack=True)          # '#' ignoré par défaut
    legende = Path(nom).stem                                # nom sans dossier ni .dat
    # solution exacte : trait noir en pointillés, par-dessus les autres
    if "exact" in nom:
        style = dict(color="k", linestyle="--", linewidth=1.3, zorder=5)
    else:
        style = dict(linewidth=1.8)
    ax_h.plot(x, h, label=legende, **style)
    ax_u.plot(x, u, label=legende, **style)

ax_h.set_ylabel("h (m)")
ax_u.set_ylabel("u (m/s)")
ax_u.set_xlabel("x (m)")
for ax in (ax_h, ax_u):
    ax.grid(True, alpha=0.3)
ax_h.legend(loc="upper right")
ax_u.legend(loc="upper left")

fig.suptitle("Saint-Venant 1D : rupture de barrage")
fig.tight_layout()
sortie = str(Path(fichiers[0]).with_suffix("")) + "_1D.png"
fig.savefig(sortie, dpi=150)
print("Figure enregistrée :", sortie)
if afficher:
    plt.show()
