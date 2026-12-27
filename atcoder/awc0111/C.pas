program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, m, i, j, l, r, w, ans: int32;
	h, t: array [1 .. NN] of int64;
	d: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for i := 1 to n do read(h[i]); readln;
	for i := 1 to n do read(t[i]); readln;
	for i := 0 to n do d[i] := 0;

	for j := 1 to m do begin
		readln(l, r, w);
		inc(d[r], w);
		dec(d[l-1], w);
	end;

	ans := 0;
	for i := n downto 1 do begin
		if h[i] + d[i] >= t[i] then inc(ans);
		inc(d[i-1], d[i]);
	end;
	writeln(ans);
end.
