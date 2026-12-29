program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);

	if s = 'ABC316' then
		writeln('No')
	else if s < 'ABC001' then
		writeln('No')
	else if s > 'ABC349' then
		writeln('No')
	else
		writeln('Yes');
end.
