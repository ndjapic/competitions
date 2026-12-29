program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, l, d, b, p, ans: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, l, d, b);

	ans := 0;
	for i := 1 to n do begin
		read(p);
		if (p >= l) and (p - d <= b) then inc(ans);
	end;
	readln;

	writeln(ans);
end.
