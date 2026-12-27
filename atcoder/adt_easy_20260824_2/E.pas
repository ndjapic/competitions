program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, m, i, j, k: int32;
	a, b, posa, posb: array [1 .. NN] of int32;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, m);

	for i := 1 to n do read(a[i]);
	readln;

	for j := 1 to m do read(b[j]);
	readln;

	setlength(s, n+m);
	i := 1;
	j := 1;

	for k := 1 to n+m do
		if (j > m) or (i <= n) and (a[i] < b[j]) then begin
			posa[i] := k;
			inc(i);
		end else begin
			posb[j] := k;
			inc(j);
		end;

	for i := 1 to n do write(posa[i], ' '); writeln;
	for j := 1 to m do write(posb[j], ' '); writeln;
end.
