program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #WA
const
	NN = 200 * 1000;
var
	n, i, x: int32;
	ans: int64;
	a, c: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for x := 1 to n do c[x] := 0;

	ans := 1-n;
	for i := 1 to n do begin
		inc(ans, i);
		read(x);
		dec(ans, c[x]);
		inc(c[x]);
		a[i] := x;
	end;
	readln;

	writeln(ans);
end.
