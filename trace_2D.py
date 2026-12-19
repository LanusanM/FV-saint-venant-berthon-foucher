"""Trace un résultat 2D écrit par ecrire_resultats_2D.

Usage : python3 trace_2D.py              (lit final2D.dat)
        python3 trace_2D.py init2D.dat
Colonnes : x, y, h, u, v, h+z, z
"""
import sys
import numpy as np
import matplotlib.pyplot as plt

nom = sys.argv[1] if len(sys.argv) > 1 else "final2D.dat"
x, y, h, u, v, H, z = np.loadtxt(nom, unpack=True)

# Remise en forme en tableaux (Nx, Ny)
xs, ys = np.unique(x), np.unique(y)
Nx, Ny = len(xs), len(ys)
h = h.reshape(Nx, Ny)
H = H.reshape(Nx, Ny)
z = z.reshape(Nx, Ny)

plt.figure(figsize=(10, 6))

# Carte de la hauteur d'eau h
plt.subplot(2, 1, 1)
plt.pcolormesh(xs, ys, h.T, shading="auto", cmap="Blues")
plt.colorbar(label="h (m)")
plt.contour(xs, ys, z.T, levels=[z.min() + 1e-3], colors="k", linewidths=0.8)
plt.gca().set_aspect("equal")
plt.xlabel("x (m)")
plt.ylabel("y (m)")
plt.title(nom + " : hauteur d'eau h")

# Coupe au milieu du canal
jm = Ny // 2
plt.subplot(2, 1, 2)
plt.fill_between(xs, 0, z[:, jm], color="0.7", label="fond z")
plt.plot(xs, H[:, jm], label="surface h+z")
plt.xlabel("x (m)")
plt.ylabel("hauteur (m)")
plt.title(f"Coupe en y = {ys[jm]:.3f} m")
plt.grid(alpha=0.3)
plt.legend()

plt.tight_layout()
plt.savefig(nom.replace(".dat", ".png"), dpi=150)
plt.show()
