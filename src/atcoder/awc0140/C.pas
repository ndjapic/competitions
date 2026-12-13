program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #dp #learn
uses
	math;
const
	NN = 200 * 1000;
var
	n, i, k, a: int32;
	dp0, dp1: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	dp0[0] := 0;
	dp1[0] := 0;

	for i := 1 to n do begin
		read(a);
		dp0[i] := max(dp0[i-1], dp1[i-1]);
		dp1[i] := max(dp0[i-1], dp1[i-1] - k) + a;
	end;
	readln;

	writeln(max(dp0[n], dp1[n]));
end.
