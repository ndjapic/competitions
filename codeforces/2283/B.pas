program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 5000;
var
	notc, tci, n, i, j, c, mx: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		for i := 1 to n do read(a[i]);
		readln;

		mx := 0;
		for i := 1 to n do begin
			c := 0;
			for j := 1 to n do
				if a[j] mod a[i] = 0 then inc(c);
			mx := max(mx, c);
		end;

		writeln(n - mx);

	end;
end.
