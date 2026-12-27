program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, x: int8;
	space: char;
	y: string;
	s: array [1 .. NN] of string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for x := 1 to n do readln(s[x]);

	readln(x, space, y);

	if s[x] = y then
		writeln('Yes')
	else
		writeln('No');
end.
