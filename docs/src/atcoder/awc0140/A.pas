program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
	INF = 1000 * 1000 * 1000;
var
	n, i: int32;
	ans: int64;
	a: array [0 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	a[0] := INF;
	ans := 0;

	for i := 1 to n do begin
		read(a[i]);
		inc(ans, a[i]);
		if a[i] > a[i-1] then inc(ans, a[i]);
	end;
	readln;

	writeln(ans);
end.
