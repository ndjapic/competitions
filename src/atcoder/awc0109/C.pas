program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200 * 1000;
var
	n, m, q, k, p, d: int32;
	a, c, shop: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m, q);

	for p := 1 to n do read(a[p]); readln;

	for d := 1 to m do begin
		read(c[d]);
		shop[d] := 0;
	end;
	readln;

	for k := 1 to q do begin
		readln(p, d);
		inc(shop[d]);
	end;

	for d := 1 to m do begin
		shop[d] := min(shop[d], c[d]);
		write(shop[d]);
		if d < m then write(' ');
	end;
	writeln;
end.
