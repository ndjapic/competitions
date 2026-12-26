program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	WW = 200 * 1000;
var
	w, i: int32;
	s: array [1 .. 2] of string;
	dp0, dp1, dp2: array [0 .. WW] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(w);
	readln(s[1]);
	readln(s[2]);

	dp0[0] := 0;
	dp1[0] := 0;
	dp2[0] := 0;

	for i := 1 to w do begin
		dp0[i] := max(max(dp0[i-1], dp1[i-1]), dp2[i-1]);
		dp1[i] := 0;
		dp2[i] := 0;

		if s[1][i] = '.' then dp1[i] := max(dp0[i-1], dp2[i-1]) + 1;
		if s[2][i] = '.' then dp2[i] := max(dp0[i-1], dp1[i-1]) + 1;
	end;

	writeln(max(max(dp0[w], dp1[w]), dp2[w]));
end.
