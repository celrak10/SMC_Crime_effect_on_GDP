capture log close
clear all
set mem 200m
set matsize 800
set more off

use dataset, clear 
tsset reg year 

synth gdppercap gdppercap invrate shvain shvaag shvams shvanms shskill density, trunit(21) trperiod(1975) xperiod(1951(1)1960) mspeperiod(1951(1)1960) counit(1 2 3 4 5 6 7 8 9 10 11 12 13 14 20) nested fig

mat weights=e(W_weights)
mat weights=weights[1..15,2]
matlist e(V_matrix)
