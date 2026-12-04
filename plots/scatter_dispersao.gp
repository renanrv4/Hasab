set title 'Hasab Plot'
set xlabel 'X'
set ylabel 'Y'
set grid
plot 'plots/scatter_dispersao.dat' using 1:2 with points pointtype 7 pointsize 1.5 title 'Data'
pause -1 'Pressione Enter para fechar o grafico'
