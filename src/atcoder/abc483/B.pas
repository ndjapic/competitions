program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, q, i, j, k, l, r, x: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, q);

	for j := 1 to n do a[j] := j;

	for i := 1 to q do begin
		read(k);
		l := 1;
		r := k;
		while l < r do begin
			x := a[l];
			a[l] := -a[r];
			a[r] := -x;
			inc(l);
			dec(r);
		end;
		if l = r then a[l] := -a[l];
	end;
	readln;

	for j := 1 to n do writeln(a[j]);
end.
