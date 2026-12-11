program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i: int32;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);

	for i := 1 to n do
		if (s[i-1] = 'n') and (s[i] = 'a') then
			write('ya')
		else
			write(s[i]);

	writeln;
end.
