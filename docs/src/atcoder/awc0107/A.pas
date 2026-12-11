program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, d, v, s, ans: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, d, v);

	ans := 0;
	for i := 1 to n do begin
		read(s);
		if s > v then inc(ans);
	end;
	readln;

	writeln(ans);
end.
