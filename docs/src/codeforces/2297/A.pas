program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 100;
var
	notc, tci, n, i, j, k, x, mx, s, c: int32;
	a, b: array [0 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, x);

		for i := 1 to n do begin
			read(a[i]);

			c := 0;
			for j := 0 to i do begin
				for k := 0 to j-1 do b[k] := a[k+1];
				b[j] := x;
				for k := j+1 to i do b[k] := a[k];

				mx := 0;
				s := 0;
				for k := 0 to i do begin
					mx := max(mx, b[k]);
					inc(s, mx);
				end;

				c := max(c, s);
			end;

			write(c);
			if i < n then write(' ');

		end;
		readln;
		writeln;

	end;
end.
