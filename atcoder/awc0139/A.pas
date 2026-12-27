program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, i, a, ans: int32;
	c: array [0 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for a := 0 to n do c[a] := 0;

	for i := 1 to n do begin
		read(a);
		inc(c[a]);
	end;
	readln;

	ans := 0;
	for a := 1 to n do
		if c[a] > c[0] then inc(ans);

	writeln(ans);
end.
