program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200 * 1000;
var
	n, m, i, u, v: int32;
	ans: int64;
	a: array [1 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for v := 1 to n do a[v] := 0;

	for i := 1 to m do begin
		readln(u, v);
		inc(a[u], v);
		inc(a[v], u);
	end;

	ans := 0;
	for v := 1 to n do
		ans := max(ans, a[v]);

	writeln(ans);
end.
