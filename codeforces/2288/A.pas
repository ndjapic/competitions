program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	XX = 20 * 1000;
	INF = 1 shl 30;
var
	notc, tci, x, l, r: int32;
	dp: array [1 .. XX] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	for x := 1 to XX do dp[x] := INF;

	for r := 1 to XX do begin
		x := r;
		l := r;
		while (l > 0) and (x <= XX) do begin
			dp[x] := min(dp[x], 2*r-l);
			dec(l);
			inc(x, l);
		end;
	end;

	for x := XX-1 downto 1 do dp[x] := min(dp[x], dp[x+1]);

	readln(notc);
	for tci := 1 to notc do begin

		readln(x);
		writeln(dp[x]);

	end;
end.
