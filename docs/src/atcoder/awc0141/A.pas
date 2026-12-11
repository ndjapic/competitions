program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, k, s, e, t, h, b: int32;
	ans: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k, s, e);

	ans := 0;
	for i := 1 to n do begin
		readln(t, h, b);
		if (s <= t) and (t <= e) and (h >= k) then inc(ans, b);
	end;

	writeln(ans);
end.
