program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 500 * 1000;
var
	n, i, l, r, x: int32;
	a, b: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 1 to n do read(a[i]);
	readln;

	l := a[1] - 1;
	r := 1 shl 30;
	while r-l > 1 do begin

		x := (l+r) div 2;
		b[1] := a[1] - x;
		i := 2;

		while (i <= n) and (b[i-1] <= 0) do begin
			b[i] := a[i] -x-1;
			inc(i);
		end;

		if (i <= n) or (b[n] > 0) then
			l := x
		else
			r := x;

	end;

	writeln(r);
end.
