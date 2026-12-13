program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	N = 10;
var
	i: int8;
	x, y, z: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function f(x: int64): int64;
begin
	result := 0;
	while x > 0 do begin
		result := 10 * result + x mod 10;
		x := x div 10;
	end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(x, y);

	for i := 3 to 10 do begin
		z := f(x + y);
		x := y;
		y := z;
	end;

	writeln(z);
end.
