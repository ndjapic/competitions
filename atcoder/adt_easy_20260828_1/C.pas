program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, m, i, j: int8;
	x: int32;
	a: array [1 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for j := 1 to m do read(a[j]);
	readln;

	for i := 1 to n do begin
		for j := 1 to m do begin
			read(x);
			dec(a[j], x);
		end;
		readln;
	end;

	j := 1;
	while (j <= n) and (a[j] <= 0) do inc(j);

	if j > n then
		writeln('Yes')
	else
		writeln('No');
end.
