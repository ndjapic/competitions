program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #binary #search
const
	NN = 100;
var
	n, i, l, r, x, c: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 1 to n do read(a[i]);
	readln;

	l := 0;
	r := n+1;
	while r-l > 1 do begin
		x := (r+l) div 2;
		c := 0;

		for i := 1 to n do
			if a[i] >= x then inc(c);

		if c >= x then
			l := x
		else
			r := x;
	end;

	writeln(l);
end.
