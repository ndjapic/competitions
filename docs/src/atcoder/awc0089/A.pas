program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, q, i, j: int32;
	s: int64;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, q);

	s := 0;
	for i := 1 to n do begin
		read(a[i]);
		inc(s, a[i]);
	end;
	readln;

	for j := 1 to q do begin
		readln(i);
		dec(s, a[i]);
		writeln(s);
	end;
end.
