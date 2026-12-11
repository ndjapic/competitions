program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Math;
const
	NN = 100;
var
	n, m, i, k, c, s: int8;
	ans: array [1 .. NN] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for k := 1 to m do ans[k] := -1;

	for i := 1 to n do begin
		readln(c, s);
		ans[c] := max(ans[c], s);
	end;

	for k := 1 to m-1 do write(ans[k], ' ');
	writeln(ans[m]);
end.
