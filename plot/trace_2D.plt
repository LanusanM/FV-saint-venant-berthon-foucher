# Trace un résultat 2D écrit par ecrire_resultats_2D
# Usage : gnuplot -c plot/trace_2D.plt resultats/final2D.dat
# Colonnes : x y h u v h+z z, avec une ligne vide après chaque i

if (ARGC > 0) { fichier = ARG1 } else { fichier = "resultats/final2D.dat" }
dy = 0.02              # pas en y = (ymax-ymin)/Ny, sert à choisir la coupe
ycoupe = 0.5
sortie = fichier[1:strlen(fichier)-4].".png"

set terminal pngcairo size 1200,800 font ",11"
set output sortie
set multiplot layout 2,1

# ---- Carte de la hauteur d'eau h, vue de dessus ----
set title fichier." : hauteur d'eau h" noenhanced
set xlabel "x (m)"
set ylabel "y (m)"
set cblabel "h (m)"
set view map
set size ratio -1
set tics out
set ytics nomirror
set palette defined (0 "white", 1 "#6baed6", 2 "#08306b")
unset key
splot fichier using 1:2:3 with pm3d

# ---- Coupe au milieu du canal : surface h+z et fond z ----
unset colorbox
set size noratio
set title sprintf("Coupe en y = %.3f m", ycoupe - dy/2)
set ylabel "hauteur (m)"
set grid
set key top right
# on ne garde que la rangée de mailles juste sous y = ycoupe (filtre awk)
coupe = sprintf("< awk '$2 >= %g && $2 < %g' %s", ycoupe - dy, ycoupe, fichier)
plot coupe using 1:7 with filledcurves y=0 lc rgb "gray70" title "fond z", \
     coupe using 1:6 with lines lw 2 lc rgb "#1f77b4" title "surface h+z"

unset multiplot
print "Figure enregistrée : ".sortie
