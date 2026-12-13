program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100 * 1000;
	INF = 1000 * 1000 * 1000 * 1000 * 1000 * 1000;
var
	n, i: int32;
	ans: boolean;
	a, b: array [1 .. NN] of int32;
	w: array [1 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n);

	for i := 1 to n do read(a[i]);
	readln;

	for i := 1 to n do read(b[i]);
	readln;

	ans := false;
	for i := 1 to n do
		if a[i] > b[i] then begin
			ans := true;
			w[i] := INF;
		end else
			w[i] := 1;

	if ans then begin
		writeln('Yes');
		for i := 1 to n-1 do write(w[i], ' ');
		writeln(w[n]);
	end else
		writeln('No');
end.
