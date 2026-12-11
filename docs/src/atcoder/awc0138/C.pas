program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #two #pointer #sliding #window
uses
	math;
const
	NN = 200 * 1000;
var
	n, l, r: int32;
	ans, k: int64;
	a, b: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	a[0] := 0;
	b[0] := 0;
	l := 1;
	ans := 0;

	for r := 1 to n do begin
		readln(a[r], b[r]);
		inc(a[r], a[r-1]);
		inc(b[r], b[r-1]);
		while b[r] - b[l-1] > k do inc(l);
		ans := max(ans, a[r] - a[l-1]);
	end;

	writeln(ans);
end.
