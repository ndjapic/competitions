program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, q, i, j: int32;
	ans: int64;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, q);

	ans := 0;
	for i := 1 to n do begin
		read(a[i]);
		inc(ans, a[i]);
	end;

	for j := 1 to q do begin
		read(i);
		dec(ans, a[i]);
		readln(a[i]);
		inc(ans, a[i]);
		writeln(ans);
	end;
end.
