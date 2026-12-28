# Vue 3D de la surface libre h+z, colorée par la hauteur d'eau h (style Fig. 21)
# Usage : gnuplot -c plot/trace_3D.plt resultats/final2D.dat
# Colonnes : x y h u v h+z z, avec une ligne vide après chaque i

if (ARGC > 0) { fichier = ARG1 } else { fichier = "resultats/final2D.dat" }
sortie = fichier[1:strlen(fichier)-4]."_3D.png"

set terminal pngcairo size 1100,650 font ",11"
set output sortie

set title fichier noenhanced
set xlabel "x (m)"
set ylabel "y (m)"
set zlabel "h+z (m)" rotate
set xrange [0:5]
set yrange [0:1]
set zrange [0:2]
set cbrange [0:1.9]
set cblabel "h (m)"
set view 55, 30, 1, 1.3
set ticslevel 0
set palette defined (0 "#3b4cc0", 0.5 "#dddddd", 1 "#b40426")
set pm3d depthorder
unset key

# surface libre colorée par h ; le fond z apparaît là où h = 0
splot fichier using 1:2:6:3 with pm3d

print "Figure enregistrée : ".sortie
