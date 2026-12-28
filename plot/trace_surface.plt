# Trace la surface libre h+z avec le fond z, et le débit hu (lac au repos, bosse §6.2, Fig. 6 et 8)
# Usage (depuis la racine du repo) :
#   gnuplot -c plot/trace_surface.plt resultats/final.dat [autres fichiers ...]
# Jusqu'à 9 fichiers (par exemple ordre 1 et MUSCL). Le fond est pris dans le premier fichier.
# Colonnes des fichiers : x  h  u  h+z  z
# L'image est enregistrée à côté du premier fichier : <premier fichier>_surface.png

if (ARGC == 0) { print "Usage : gnuplot -c plot/trace_surface.plt fichier1.dat [fichier2.dat ...]"; exit }
sortie = ARG1[1:strlen(ARG1)-4]."_surface.png"

set terminal pngcairo size 1000,750 font ",11"
set output sortie
set multiplot layout 2,1 title "Saint-Venant 1D avec topographie" noenhanced

set grid
set key noenhanced top right
unset xlabel

# surface libre et fond
set ylabel "h + z (m)"
plot ARG1 using 1:5 with filledcurves y=0 lc rgb "gray70" title "fond z", \
     for [k=1:ARGC] ARGV[k] using 1:4 with lines lt k lw 2 title ARGV[k]

# débit hu = h * u (constant à l'état stationnaire)
set ylabel "hu (m^2/s)"
set xlabel "x (m)"
plot for [k=1:ARGC] ARGV[k] using 1:($2*$3) with lines lt k lw 2 title ARGV[k]

unset multiplot
print "Figure enregistrée : ".sortie
