program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, l, r, m, p, k, ans: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, l, r, m);
	ans := 0;

	for i := 1 to n do begin
		readln(p, k);
		if (l <= p) and (p <= r) and (k <= m) then inc(ans);
	end;

	writeln(ans);
end.
