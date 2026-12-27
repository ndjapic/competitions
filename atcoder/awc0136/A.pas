program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #stack #learn
const
	NN = 500 * 1000;
var
	n, m, i, j, x: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	m := 0;

	for i := 1 to n do begin
		read(x);
		if (m = 0) or (x <> a[m]) then begin
			inc(m);
			a[m] := x;
		end;
	end;
	readln;

	for j := 1 to m do writeln(a[j]);
end.
