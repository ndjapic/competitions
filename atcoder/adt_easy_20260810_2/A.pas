program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	ans: int8;
	ch: char;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);

	ans := 0;
	for ch in s do
		if (ch = 'i') or (ch = 'j') then
			inc(ans);

	writeln(ans);
end.
