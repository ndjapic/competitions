program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, generics.defaults, math;
const
	NN = 1000;
var
	n, m, i, j, c, li: int32;
	ans: int64;
	l: array [1 .. NN] of tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n);
	for c := 1 to n do l[c] := tlist<int32>.create;

	for i := 1 to n do begin
		readln(c, li);
		j := l[c].add(li);
		l[c].exchange(j, random(j+1));
	end;

	ans := 0;
	for c := 1 to n do begin
		m := l[c].count;
		if m > 1 then begin
			l[c].sort;
			for j := 0 to m-1 do
				inc(ans, (j - m + 1 + j) * l[c][j]);
		end;
		l[c].free;
	end;

	writeln(ans);
end.
