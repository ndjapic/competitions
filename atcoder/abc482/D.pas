program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #AC
uses
	Math;
const
	NN = 200 * 1000;
var
	n, i, k, t1, t2, ans: int32;
	x: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 1 to n do read(x[i]);
	readln;

	i := 1;
	for k := 1 to n do begin
		ans := x[n] - x[1];
		if x[k] - x[1] <= x[n] - x[k] then begin
			while x[i] - x[1] < x[n] - x[i] do inc(i);
			t1 := x[i] - x[k];
			t2 := max(x[n] - x[i], x[k] - x[1]);
		end else begin
			while x[i] - x[1] > x[n] - x[i] do dec(i);
			t1 := x[k] - x[i];
			t2 := max(x[n] - x[k], x[i] - x[1]);
		end;
		ans := min(ans, t1 + t2);
		writeln(ans div 2);
	end;
end.
