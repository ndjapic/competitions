program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, h, i: int8;
	ans: boolean;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);
	h := (n+1) div 2;

	ans := odd(n) and (s[h] = '/');
	for i := 1 to h-1 do
		if ans then ans := (s[i] = '1') and (s[h+i] = '2');

	if ans then
		writeln('Yes')
	else
		writeln('No');
end.
