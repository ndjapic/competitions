program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200 * 1000;
var
	n, k, i, a, mx, ans: int32;
	c: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	for a := 1 to k do c[a] := 0;

	mx := 0;
	for i := 1 to n do begin
		read(a);
		inc(c[a]);
		mx := max(mx, c[a]);
	end;
	readln;

	ans := 0;
	for a := 1 to k do
		if c[a]+1 >= mx then inc(ans);

	writeln(ans);
end.
