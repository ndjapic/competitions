program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	o: int8;
	ch: char;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);
	o := 0;

	for ch in s do
		if ch = 'o' then inc(o);

	if odd(o) then
		writeln('odd')
	else
		writeln('even');
end.
