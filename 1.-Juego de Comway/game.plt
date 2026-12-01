reset
set terminal qt size 650,650 enhanced title "Juego de la Vida - Conway"

unset key
set size square
set palette defined (0 "#f2f2f2", 1 "#111111")
unset colorbox

delay_s = 0.10

# Obtiene el número de bloques (en Gnuplot, STATS_blocks refleja los bloques separados por líneas en blanco)
stats "arreglos.dat" nooutput
N_iter = (exists("STATS_blocks") && STATS_blocks > 0) ? STATS_blocks : 1

do for [k=0:N_iter-1] {
    set title sprintf("Iteracion n = %d", k)
    plot "arreglos.dat" index k matrix with image
    pause delay_s
}
