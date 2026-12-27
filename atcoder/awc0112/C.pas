program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #dp
const
	KK = 10 * 1000;
	PRIME = 1000 * 1000 * 1000 + 7;
var
	n, i, j, k, p: int32;
	dp: array [0 .. KK] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	for j := 0 to k do dp[j] := 0;
	dp[0] := 1;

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
