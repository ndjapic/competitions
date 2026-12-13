program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #two #pointer #sliding #window
uses
	math;
const
	NN = 200 * 1000;
var
	n, d, l, r, p: int32;
	ans: int64;
	x: array [1 .. NN] of int32;
	s: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, d);

	s[0] := 0;
	l := 1;
	ans := 0;

	for r := 1 to n do begin
		readln(x[r], p);
		s[r] := s[r-1] + p;
		while x[r] - x[l] >= d do inc(l);
		ans := max(ans, s[r] - s[l-1]);
	end;

	writeln(s[n] - ans);
end.
