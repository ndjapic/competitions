program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 1000 * 1000;
var
	n, k, d, i, a: int32;
	ans: int64;
	s: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k, d);

	s[0] := 0;
	for i := 1 to n do begin
		read(a);
		s[i] := s[i-1] + a;
	end;
	readln;

	ans := low(int64);
	for i := max(1, d-k+1) to min(n-k+1, d) do
		ans := max(ans, s[i+k-1] - s[i-1]);

	writeln(ans);
end.
