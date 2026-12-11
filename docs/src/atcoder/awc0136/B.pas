program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 500 * 1000;
var
	n, m, i, j, b, limit, h, ans: int32;
	a: array[1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for i := 1 to n do read(a[i]);
	readln;

	limit := 1 shl 30;
	for j := 1 to m do begin
		read(b);
		limit := min(limit, b)
	end;
	readln;

	h := 0;
	ans := 0;
	for i := 1 to n do
		if h + a[i] <= limit then begin
			inc(h, a[i]);
			inc(ans);
		end;

	writeln(ans);
end.
