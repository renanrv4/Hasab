set title 'Hasab Plot'
set xlabel 'X'
set ylabel 'Y'
set grid
set style data histograms
set style fill solid
plot 'plots/bar_vendas.dat' using 2:xtic(1) with boxes title 'Vendas'
pause -1 'Pressione Enter para fechar o grafico'
