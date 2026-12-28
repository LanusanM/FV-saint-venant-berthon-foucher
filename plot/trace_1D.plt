# Trace h et u pour un ou plusieurs résultats 1D (rupture de barrage, Fig. 2 et 3)
# Usage (depuis la racine du repo) :
#   gnuplot -c plot/trace_1D.plt resultats/final.dat resultats/exacte.dat
# Jusqu'à 9 fichiers. Un fichier dont le nom contient "exact" est tracé en pointillés noirs.
# Colonnes des fichiers : x  h  u  h+z  z
# L'image est enregistrée à côté du premier fichier : <premier fichier>_1D.png

if (ARGC == 0) { print "Usage : gnuplot -c plot/trace_1D.plt fichier1.dat [fichier2.dat ...]"; exit }
sortie = ARG1[1:strlen(ARG1)-4]."_1D.png"

set terminal pngcairo size 1000,750 font ",11"
set output sortie
set multiplot layout 2,1 title "Saint-Venant 1D" noenhanced

# style : pointillés noirs pour la solution exacte, couleurs sinon
exact(k) = strstrt(ARGV[k], "exact") > 0
couleur(k) = exact(k) ? -1 : k
tirets(k)  = exact(k) ? 2 : 1

set grid
set key noenhanced top right
set ylabel "h (m)"
unset xlabel
plot for [k=1:ARGC] ARGV[k] using 1:2 with lines lt couleur(k) dt tirets(k) lw 2 title ARGV[k]

set ylabel "u (m/s)"
set xlabel "x (m)"
plot for [k=1:ARGC] ARGV[k] using 1:3 with lines lt couleur(k) dt tirets(k) lw 2 title ARGV[k]

unset multiplot
print "Figure enregistrée : ".sortie
