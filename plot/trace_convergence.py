"""Trace la courbe de convergence : erreur L1 en fonction de h (pas d'espace), en échelle log-log.
La pente de la courbe (positive) est directement l'ordre de convergence.

Usage : python3 convergence.py                 (lit erreur1D.txt)
        python3 convergence.py mon_fichier.txt

Format attendu : deux colonnes, une ligne par calcul (lignes '#' ignorées)
    Nx   erreur          (nombre de mailles)
ou  dx   erreur          (pas d'espace, détecté si la 1re colonne est < 1)
"""
import sys
import numpy as np
import matplotlib.pyplot as plt

L = 10.0   # longueur du domaine (xmax - xmin), sert à passer de Nx à h = L/Nx

nom = sys.argv[1] if len(sys.argv) > 1 else "erreur1D.txt"
data = np.loadtxt(nom, ndmin=2)
col, err = data[:, 0], data[:, 1]

en_dx = np.all(col < 1.0)
dx = col if en_dx else L / col           # pas d'espace h
ordre = np.argsort(dx)[::-1]             # du plus grossier au plus fin
dx, err = dx[ordre], err[ordre]
inv_h = 1.0 / dx                         # abscisse : 1/h

print(f"{'h':>10} {'erreur L1':>14} {'ordre':>8}")
for k in range(len(err)):
    p = "" if k == 0 else f"{np.log(err[k-1]/err[k]) / np.log(dx[k-1]/dx[k]):8.3f}"
    print(f"{dx[k]:>10g} {err[k]:>14.6e} {p:>8}")

pente = np.polyfit(np.log(dx), np.log(err), 1)[0]
print(f"\nOrdre moyen (régression log-log) : {pente:.3f}")

fig, ax = plt.subplots(figsize=(6, 4.5))
# Erreur L1 en fonction de h, en échelle log-log : pente positive = ordre de convergence
ax.loglog(dx, err, "o-", label=f"erreur L1 (ordre ≈ {pente:.2f})")

ref = err[-1] * (dx / dx[-1])            # droite de pente 1 passant par le point le plus fin
ax.loglog(dx, ref, "k", linewidth=1, label="pente d'ordre 1")

ax.set_xlabel("h (pas d'espace)")
ax.set_ylabel("erreur L1")
ax.set_title("Convergence : rupture de barrage 1D")
ax.grid(True, which="both", alpha=0.3)
ax.legend()
fig.tight_layout()
fig.savefig("convergence.png", dpi=150)
plt.show()
