program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200;
var
	n, q, i, j, k: int32;
	a: array [1 .. NN+1] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k, q);

	for i := 1 to k do read(a[i]);
	readln;
	a[k+1] := n+1;

	for j := 1 to q do begin
		read(i);
		if a[i+1] - a[i] > 1 then inc(a[i]);
	end;
	readln;

	for i := 1 to k-1 do write(a[i], ' ');
	writeln(a[k]);
end.
