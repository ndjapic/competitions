program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 100;
var
	n, i, c, mx: int8;
	a: array [1 .. NN] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for c := 1 to n do a[c] := 0;

	mx := 1;
	for i := 1 to n do begin
		read(c);
		inc(a[c]);
		mx := max(mx, a[c]);
	end;
	readln;

	writeln(n - mx);
end.
