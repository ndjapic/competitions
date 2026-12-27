program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, x: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, x);

	writeln(chr(ord('A') + (x-1) div n));
end.
