set title 'Hasab Plot'
set xlabel 'X'
set ylabel 'Y'
set grid
plot 'plots/plot_quadratica.dat' using 1:2 with linespoints title 'Data'
pause -1 'Pressione Enter para fechar o grafico'
