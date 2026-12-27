program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	x: int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(x);

	writeln(x mod 3 + 1);
end.
