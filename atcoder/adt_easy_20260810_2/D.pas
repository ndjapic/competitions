program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, m, i, j: int8;
	ans: array [1 .. NN] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for j := 1 to m do ans[j] := 0;

	for i := 1 to n do begin
		read(j);
		dec(ans[j]);
		readln(j);
		inc(ans[j]);
	end;

	for j := 1 to m do writeln(ans[j]);
end.
