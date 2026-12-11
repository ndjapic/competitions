program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 500 * 1000;
var
	n, i, k, x: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	read(a[1], a[2]);
	if a[1] > a[2] then begin
		x := a[1];
		a[1] := a[2];
		a[2] := x;
	end;

	for k := 3 to n do begin
		read(a[k]);
		i := k-1;
		while (i >= k-3) and (a[i] > a[i+1]) do begin
			x := a[i];
			a[i] := a[i+1];
			a[i+1] := x;
			dec(i);
		end;
		writeln(a[k-2]);
	end;
	readln;
end.
