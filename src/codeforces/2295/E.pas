program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200 * 1000;
	XX = 1000;
var
	notc, tci, n, i, x, y, mx, my: int32;
	a: array [1 .. NN] of record
		x, y: int32;
	end;
	c: array [1 .. XX+1, 1 .. XX+1] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		mx := 0;
		my := 0;
		for i := 1 to n do begin
			readln(x, y);
			mx := max(mx, x);
			my := max(my, y);
			a[i].x := x;
			a[i].y := y;
		end;

		for x := 1 to mx+1 do
			for y := 1 to my+1 do c[x, y] := 0;

		for i := 1 to n do inc(c[a[i].x, a[i].y]);

		for x := mx downto 1 do
			for y := my downto 1 do
				{inc(c[x, y], c[x, y+1] + c[x+1, y] - c[x+1, y+1]);}
				inc(c[x, y], max(c[x, y+1], c[x+1, y]));

		writeln(c[1, 1]);

	end;
end.
