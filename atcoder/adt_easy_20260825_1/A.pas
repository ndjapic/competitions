program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	ch: char;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);

	for ch in s do
		if ch = '2' then write('2');
	writeln;
end.
