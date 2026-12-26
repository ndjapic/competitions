program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, i, i0, x, a: int32;
	b: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, x);

	i0 := -1;
	for i := 1 to n do begin
		readln(a, b[i]);
		if (a <= x) and ((i0 = -1) or (b[i] > b[i0])) then i0 := i;
	end;

	writeln(i0);
end.
