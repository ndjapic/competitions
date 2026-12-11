program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, p: int8;
	ans: boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	ans := true;
	for i := 1 to n do begin
		read(p);
		if ans then
			ans := (p+9) div 10 = (i+9) div 10;
	end;

	if ans then
		writeln('Yes')
	else
		writeln('No');
end.
