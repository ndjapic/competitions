program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	p: string;
	l: int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(p);
	readln(l);

	if length(p) >= l then
		writeln('Yes')
	else
		writeln('No');
end.
