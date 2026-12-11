program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 6000;
	INF = int64(1) shl 60;
var
	n, i, j: int32;
	l, p: array [1 .. NN] of int32;
	dp: array [1 .. NN, 1 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 1 to n do readln(l[i], p[i]);

	for j := 1 to n do
		if j < l[n] then
			dp[n, j] := INF
		else
			dp[n, j] := p[n];

	for i := n-1 downto 1 do
		for j := 1 to n do begin
			dp[i, j] := dp[i+1, j];
			if (j >= l[i]) and(j < n) then
				dp[i, j] := min(dp[i, j], p[i] + dp[i+1, j+1]);
		end;

	if dp[1, 1] >= INF then dp[1, 1] := -1;
	writeln(dp[1, 1]);
end.
