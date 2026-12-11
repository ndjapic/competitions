program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	n, l, r, ans: int32;
	k, a: int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);
	ans := 0;
	l := 0;

	for r := 1 to n do begin
		read(a);
		if a < k then
			l := r
		else
			ans := max(ans, r-l);
	end;
	readln;

	writeln(ans);
end.
