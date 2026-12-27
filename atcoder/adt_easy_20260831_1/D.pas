program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	while n mod 2 = 0 do n := n div 2;
	while n mod 3 = 0 do n := n div 3;

	if n = 1 then
		writeln('Yes')
	else
		writeln('No');
end.
