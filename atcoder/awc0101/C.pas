program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #tree #dfs
uses
	generics.collections, math;
const
	NN = 200 * 1000;
var
	n, i, p, ans: int32;
	d: array [0 .. NN] of int32;
	c: array [0 .. NN] of tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

procedure dfs(p: int32);
var
	i, a: int32;
begin
	a := 0;
	for i in c[p] do begin
		dfs(i);
		if d[i] > 0 then
			inc(a)
		else
			dec(a);
	end;
	d[p] := max(d[p], a);
	if d[p] > 0 then inc(ans);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for p := 0 to n do c[p] := tlist<int32>.create;

	for i := 1 to n do begin
		readln(p, d[i]);
		c[p].add(i);
	end;

	ans := 0;
	for i in c[0] do dfs(i);
	writeln(ans);
	for p := 0 to n do c[p].free;
end.
