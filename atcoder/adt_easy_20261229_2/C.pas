program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	s, t: string;
	d1, d2: int8;
	c1, c2: boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);
	readln(t);

	d1 := abs(ord(s[1]) - ord(s[2]));
	d2 := abs(ord(t[1]) - ord(t[2]));

	c1 := (d1 = 1) or (d1 = 4);
	c2 := (d2 = 1) or (d2 = 4);

	if c1 = c2 then
		writeln('Yes')
	else
		writeln('No');
end.
