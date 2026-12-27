program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 100 * 1000;
var
	n, i, k, c, m: int32;
	d, s, ans: int64;
	a: array [1 .. NN] of int32;
	b: array [1 .. NN] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, d, k, c);

	ans := 0;
	m := 0;
	s:= 0;
	for i := 1 to n do begin
		readln(a[i], b[i]);
		if b[i] = 1 then a[i] := max(a[i] - c, 0);
		ans := max(ans, a[i]);
		if a[i] > k then begin
			inc(s, a[i] - k);
			inc(m);
		end;
	end;

	if m > 1 then ans := max(ans, s+k);
	if ans < d then ans := -1;
	writeln(ans);
end.
