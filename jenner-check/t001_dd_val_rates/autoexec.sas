/* cap input rows for the captured run */
options obs=100;

/* sample data standing in for the RADARS libraries the script reads */
libname sum '.';
libname dpop '.';
libname iqvia '.';
libname nmufmt '.';

data sum.ddsummaryfile4q22;
	do yearquarter = 20181, 20182, 20224;
		do drug = 840, 210, 1110, 810, 820, 830, 999;
			do zip = 039, 997, 100;
				cases = mod(yearquarter + drug + zip, 5);
				output;
			end;
		end;
	end;
run;

data dpop.rmpds_popest_zcta3_acs5;
	do yearquarter = 20181, 20182, 20224;
		do zip = 039, 997, 100;
			pop = 10000 + zip * 10;
			output;
		end;
	end;
run;

data iqvia.denominators;
	do yearquarter = 20181, 20182, 20224;
		do dg = 1 to 4;
			do zip = 039, 997, 100;
				rx = 500 + dg * 25 + zip;
				dd_weight = 1.1;
				output;
			end;
		end;
	end;
run;
