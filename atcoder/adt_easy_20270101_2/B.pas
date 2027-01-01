program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, x, o: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, x);

	o := (x-1) div n;

	writeln(chr(ord('A') + o));
end.
