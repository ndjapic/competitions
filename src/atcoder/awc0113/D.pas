program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #dp
uses
	math;
const
	NN = 1000 * 1000;
var
	n, k, i, a: int32;
	dp: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	dp[0] := 0;

	for i := 1 to k-1 do begin
		read(a);
		dp[i] := dp[i-1] + a;
	end;

	for i := k to n do begin
		read(a);
		dp[i] := max(dp[i-1] + a, dp[i-k]);
	end;

	readln;
	writeln(dp[n]);
end.
