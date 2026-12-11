program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 10 * 1000;
var
	n, d, i, j, s, ans: int32;
	a: int8;
	t: array [1 .. NN] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, d);
	for i := 1 to n do read(t[i]);
	readln;

	ans := 0;
	for i := 1 to n do begin
		s := 0;

		for j := 1 to d do begin
			read(a);
			inc(s, abs(a - t[i]));
		end;
		readln;

		ans := max(ans, s);
	end;

	writeln(ans);
end.
