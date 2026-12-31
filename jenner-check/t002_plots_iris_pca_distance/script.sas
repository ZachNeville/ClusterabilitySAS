/* Setup for the plots later on */
proc princomp data = sashelp.iris out = iris_pca;
	var SepalLength SepalWidth PetalLength PetalWidth;
run;

proc distance data = sashelp.iris method = EUCLID out = iris_dist;
	var interval(SepalLength SepalWidth PetalLength PetalWidth / std = STD);
run;

proc iml;
	use work.iris_dist;
	read all var _ALL_ into x;
	y = ( remove(vech(X), cusum( 1 || (ncol(X):2) )) )`;
	create iris_dist2 from y[colname = 'y'];
	append from y;
	close work.iris_dist;
quit;

/* Generate the plots */
/* iris PCA scores */
proc sgplot data = iris_pca;
	title height = 2.5 font = 'Cambria Math' 'iris';
	histogram Prin1 / fillattrs = (color = "CX445694");
	xaxis label = 'First Principal Component Score' labelattrs = (Family = Cambria Size = 16);
	yaxis label = 'Percent' labelattrs = (Family = Cambria Size = 16);
run;

/* iris pairwise distances */
proc sgplot data = iris_dist2;
	title height = 2.5 font = 'Cambria Math' 'iris';
	histogram y / fillattrs = (color = "CXA23A2E");
	xaxis label = 'Pairwise Distance' labelattrs = (Family = Cambria Size = 16);
	yaxis label = 'Percent' labelattrs = (Family = Cambria Size = 16);
run;
