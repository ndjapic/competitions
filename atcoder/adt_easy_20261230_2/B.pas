program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	strutils;
var
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);

	if rightstr(s, 3) = 'san' then
		writeln('Yes')
	else
		writeln('No');
end.
