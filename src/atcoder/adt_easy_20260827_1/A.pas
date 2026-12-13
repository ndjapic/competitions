program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, i, p, q, r, s: int8;
	a, b: array [1 .. NN] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, p, q, r, s);

	for i := 1 to n do begin
		read(a[i]);
		b[i] := a[i];
	end;

	for i := 0 to q-p do begin
		b[p+i] := a[r+i];
		b[r+i] := a[p+i];
	end;

	for i := 1 to n-1 do write(b[i], ' ');
	writeln(b[n]);
end.
