program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	N = 30;
var
	b, r: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(b, r);
	writeln((N - b) * (N - r));
end.
