program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #dp #unsolved
uses
	math;
const
	NN = 2000;
	KK = 10 * 1000;
	PRIME = 1000 * 1000 * 1000 + 7;
var
	n, i, j, k, v, w: int32;
	dp0, dp1: array [0 .. NN, 0 .. KK] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	for j := 0 to k do begin
		dp0[0, j] := 0;
		dp1[0, j] := 0;
	end;

	for i := 1 to n do begin
		read(p);
		for j := k downto p do begin
			inc(dp[j], dp[j-p]);
			if dp[j] >= PRIME then dec(dp[j], PRIME);
		end;
	end;
	readln;

	writeln(dp[k]);
end.
