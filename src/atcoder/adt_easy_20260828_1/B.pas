program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	sysutils;
var
	n: int8;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);

	if (n >= 3) and (rightstr(s, 3) = 'tea') then
		writeln('Yes')
	else
		writeln('No');
end.
