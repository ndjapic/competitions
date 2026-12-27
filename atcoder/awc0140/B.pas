program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #prefix #sum #learn
const
	NN = 200 * 1000;
var
	n, m, i, j, l, r, k: int32;
	a: array [0 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	a[0] := 0;
	for i := 1 to n do begin
		read(a[i]);
		inc(a[i], a[i-1]);
	end;
	readln;

	for j := 1 to m do begin
		readln(l, r, k);
		if a[r] - a[l-1] >= k then
			writeln('Dangerous')
		else
			writeln('Safe');
	end;
end.
