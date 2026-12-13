program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, m, i, j, k: int32;
	ans: int64;
	t: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m, k);

	for i := 1 to n do read(t[i]);
	readln;

	for j := 1 to m do begin
		read(i);
		t[i] := 0;
	end;
	if m > 0 then readln;

	ans := 0;
	for i := 1 to n do inc(ans, t[i] div k);
	writeln(ans);
end.
