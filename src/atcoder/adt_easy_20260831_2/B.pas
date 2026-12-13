program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	n, i, p, q, d, ans: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, p, q);

	read(ans);
	for i := 2 to n do begin
		read(d);
		ans := min(ans, d);
	end;

	ans := min(p, ans + q);
	writeln(ans);
end.
