/* cars. From base R software. Original source: Ezekiel, M. (1930) Methods of Correlation Analysis. Wiley. */
data cars;
	input speed dist @@;
	datalines; 
	4 2 4 10 7 4 7 22 8 16 9 10 10 18 10 26 10 34 11 17
	11 28 12 14 12 20 12 24 12 28 13 26 13 34 13 34 13 46 14 26
	14 36 14 60 14 80 15 20 15 26 15 54 16 32 16 40 17 32 17 40
	17 50 18 42 18 56 18 76 18 84 19 36 19 46 19 68 20 32 20 48
	20 52 20 56 20 64 22 66 23 54 24 70 24 92 24 93 24 120 25 85
	;
run;
/* cars */
proc sgplot data = cars noautolegend;
	title height = 2.5 font = 'Cambria Math' 'cars';
	styleattrs
		datacolors = (CX445694 CXA23A2E CX01665E)
		datasymbols = (star circle plus);
	xaxis label = "speed" labelattrs = (Family = Cambria Size = 16);
	yaxis label = "dist" labelattrs = (Family = Cambria Size = 16);
	scatter x = speed y = dist / markerattrs = (symbol = star size = 10);
run;
