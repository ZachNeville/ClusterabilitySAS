/* Create data sets to be used in the examples */

/* 2d normals, 1 cluster */
data normals1;
	call streaminit(1234);
	do i = 1 to 150;
		x = rand('normal', 0, 1);
		y = rand('normal', 4, 1);
		color = "CX445694";
		output;
	end;
	drop i;
run;
/* 2d normals, 2 clusters close but not overlapping */
data normals2;
	call streaminit(1234);
	do i = 1 to 75;
		x = rand('normal', -3, 1);
		y = rand('normal', -2, 1);
		color = "CX445694";
		output;
		x = rand('normal', 1, 1);
		y = rand('normal', 1, 1);
		color = "CXA23A2E";
		output;
	end;
	drop i;
run;
/* 2d normals, 3 clusters pretty far apart */
data normals3;
	call streaminit(1234);
	do i = 1 to 50;
		x = rand('normal', 3, 1);
		y = rand('normal', 0, 1);
		color = "CX445694";
		output;
		x = rand('normal', 0, 1);
		y = rand('normal', 3, 1);
		color = "CXA23A2E";
		output;
		x = rand('normal', 3, 1);
		y = rand('normal', 6, 1);
		color = "CX01665E";
		output;
	end;
	drop i;
run;
/* normals1 */
ods graphics / attrpriority=none;
proc sgplot data = normals1 noautolegend;
	title height = 2.5 font = 'Cambria Math' 'normals1';
	styleattrs
		datacolors = (CX445694 CXA23A2E CX01665E)
		datasymbols = (star circle triangle);
	xaxis label = "x" labelattrs = (Family = Cambria Size = 16);
	yaxis label = "y" labelattrs = (Family = Cambria Size = 16);
	scatter x = x y = y / group = color markerattrs = (size = 10);
run;
ods graphics / reset = attrpriority;

/* normals2 */
ods graphics / attrpriority=none;
proc sgplot data = normals2 noautolegend;
	title height = 2.5 font = 'Cambria Math' 'normals2';
	styleattrs
		datacolors = (CX445694 CXA23A2E CX01665E)
		datasymbols = (star circle triangle);
	xaxis label = "x" labelattrs = (Family = Cambria Size = 16);
	yaxis label = "y" labelattrs = (Family = Cambria Size = 16);
	scatter x = x y = y / group = color markerattrs = (size = 10);
run;
ods graphics / reset = attrpriority;

/* normals3 */
ods graphics / attrpriority=none;
proc sgplot data = normals3 noautolegend;
	title height = 2.5 font = 'Cambria Math' 'normals3';
	styleattrs
		datacolors = (CX445694 CXA23A2E CX01665E)
		datasymbols = (star circle triangle);
	xaxis label = "x" labelattrs = (Family = Cambria Size = 16);
	yaxis label = "y" labelattrs = (Family = Cambria Size = 16);
	scatter x = x y = y / group = color markerattrs = (size = 10);
run;
ods graphics / reset = attrpriority;
