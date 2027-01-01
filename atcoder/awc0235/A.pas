program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, l, i, a, b, ans: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, l);

	ans := 0;
	for i := 1 to n do begin
		readln(a, b);
		if (b = 0) and (l <= a) then inc(ans);
	end;

	writeln(ans);
end.
