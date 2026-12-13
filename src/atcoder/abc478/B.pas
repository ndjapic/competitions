program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 100;
var
	n, i, j, k, v, ans: int32;
	w: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, v);

	ans := 0;
	for i := 1 to n do begin
		read(w[i]);
		for j := 1 to min(i-1, v-i-1) do
			for k := 1 to min(j-1, v-i-j) do
				ans := max(ans, w[i] + w[j] + w[k]);
	end;
	readln;

	writeln(ans);
end.
