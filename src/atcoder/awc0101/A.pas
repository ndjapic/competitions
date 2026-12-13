program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #graph #intro
const
	NN = 200 * 1000;
var
	n, m, i, j, u, v, w, ans: int32;
	s, t: array [1 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for i := 1 to n do begin
		read(s[i]);
		t[i] := 0;
	end;
	readln;

	for j := 1 to m do begin
		readln(u, v, w);
		inc(t[u], w);
		inc(t[v], w);
	end;

	ans := 0;
	for i := 1 to n do
		if t[i] < s[i] then inc(ans);

	writeln(ans);
end.
