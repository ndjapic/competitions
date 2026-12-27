program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200;
var
	n, i, j, c, ans: int32;
	a, b: array [0 .. NN] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 0 to n-1 do read(a[i]); readln;
	for i := 0 to n-1 do read(b[i]); readln;

	ans := 0;
	for i := 0 to n-1 do begin
		b[n+i] := b[i];

		c := 0;
		for j := 0 to n-1 do
			if a[j] = b[i+j] then inc(c);

		ans := max(ans, c);
	end;

	writeln(ans);
end.
