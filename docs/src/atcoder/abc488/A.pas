program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	s, t, u: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);
	readln(t);
	readln(u);

	if (u[1] <> s[1]) and (u[1] <> s[2]) then
		writeln('No')
	else if (u[2] <> t[1]) and (u[2] <> t[2]) then
		writeln('No')
	else
		writeln('Yes');
end.
