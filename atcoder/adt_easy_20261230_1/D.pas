program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	i, k, g, m, x, y, z: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(k, g, m);

	x := 0;
	y := 0;

	for i := 1 to k do
		if x = g then
			x := 0
		else if y = 0 then
			y := m
		else begin
			z := min(g-x, y);
			dec(y, z);
			inc(x, z);
		end;

	writeln(x, ' ', y);
end.
