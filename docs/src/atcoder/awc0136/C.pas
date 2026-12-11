program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #dp #2d #learn
uses
	math;
const
	NN = 5000;
var
	n, l, r, p: int32;
	s, dp: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	s[0] := 0;
	dp[0] := 0;

	for r := 1 to n do begin
		read(p);
		s[r] := s[r-1] + p;

		dp[r] := max(s[r] * r, dp[r-1] + s[r] - s[r-1]);
		for l := 1 to r do
			dp[r] := max(dp[r], dp[l-1] + (s[r] - s[l-1]) * (r-l+1));
	end;
	readln;

	writeln(dp[n]);
end.
