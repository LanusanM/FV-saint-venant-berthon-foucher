# Courbe de convergence : erreurs L1 et L2 en fonction du pas dx (échelle log-log)
# Usage (depuis la racine du repo) :
#   gnuplot -c plot/trace_convergence.plt resultats/convergence.dat
# Colonnes du fichier : Nx  dx  erreur_L1  erreur_L2   (une ligne par maillage)
# Les pentes (ordres de convergence) sont calculées par moindres carrés et affichées.

if (ARGC > 0) { fichier = ARG1 } else { fichier = "resultats/convergence.dat" }
sortie = fichier[1:strlen(fichier)-4].".png"

# ajustement log(erreur) = p*log(dx) + c  ->  p = ordre de convergence
set fit quiet
set fit logfile "/dev/null"
f1(x) = p1*x + c1
f2(x) = p2*x + c2
fit f1(x) fichier using (log($2)):(log($3)) via p1, c1
fit f2(x) fichier using (log($2)):(log($4)) via p2, c2
print sprintf("Ordre L1 = %.2f   Ordre L2 = %.2f", p1, p2)

# droite de pente 1 qui part du premier point (maillage le plus grossier)
stats fichier every ::0::0 using 2 nooutput
dx0 = STATS_max
stats fichier every ::0::0 using 3 nooutput
e0  = STATS_max

set terminal pngcairo size 900,650 font ",11"
set output sortie
set logscale xy
set grid
set key top left noenhanced
set xlabel "dx (m)"
set ylabel "erreur"
set title "Convergence en maillage"
set format y "10^{%L}"

plot fichier using 2:3 with linespoints pt 7 lw 2 title sprintf("erreur L1 (pente %.2f)", p1), \
     fichier using 2:4 with linespoints pt 5 lw 2 title sprintf("erreur L2 (pente %.2f)", p2), \
     e0*(x/dx0) with lines dt 2 lc rgb "gray40" title "pente 1 (référence)"

print "Figure enregistrée : ".sortie
