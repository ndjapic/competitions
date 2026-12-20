program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	d: int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(d);
	writeln(24-d);
end.
