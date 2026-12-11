program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, i, i0, mu: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	mu := 0;
	for i := 1 to n do begin
		read(a[i]);
		inc(mu, a[i]);
	end;
	readln;

	i0 := 1;
	for i := 1 to n do
		if abs(n * a[i0] - mu) < abs(n * a[i] - mu) then i0 := i;

	writeln(i0);
end.
