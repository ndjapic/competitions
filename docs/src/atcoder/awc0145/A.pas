program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, m, p, i, d, v: int32;
	ans: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m, p);

	ans := 0;
	for i := 1 to n do begin
		readln(d, v);
		if d <= m then inc(ans, v);
	end;

	writeln(ans * (100 - p) div 100);
end.
