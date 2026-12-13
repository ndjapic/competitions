program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 100;
var
	n, i, x, p: int8;
	r, s, ans: int32;
	imp: array [0 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for r := 0 to NN do imp[r] := 0;

	for i := 1 to n do begin
		readln(x, p);
		inc(imp[abs(x)], p);
	end;

	ans := 0;
	s := 0;
	for r := 0 to NN do begin
		inc(s, imp[r]);
		ans := max(ans, s - sqr(r));
	end;

	writeln(ans);
end.
