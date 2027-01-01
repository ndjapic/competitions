program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	x, y, i, j, c: int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(x, y);

	c := 0;
	for i := 1 to 6 do
		for j := 1 to 6 do
			if (i+j >= x) or (abs(i-j) >= y) then inc(c);

	writeln(c/36:0:9);
end.
