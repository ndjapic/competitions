program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i: int8;
	s, t: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);
	readln(t);

	i := 1;
	while (i <= n) and ((t[i] = '*') or (t[i] = s[i])) do inc(i);

	if i > n then
		writeln('Yes')
	else
		writeln('No');
end.
