program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100 * 1000;
var
	n, m, i, j, k, x: int32;
	ans: int64;
	p, q: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for i := 1 to n do read(p[i]); readln;
	for i := 1 to n do read(q[i]); readln;

	for j := 1 to m do begin
		read(k);
		ans := 0;

		for x := 1 to k do begin
			read(i);
			inc(ans, p[i] - q[i]);
		end;

		readln;
		writeln(ans);
	end;
end.
