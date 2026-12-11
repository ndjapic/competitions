program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #graph #dsu
uses
	math;
const
	NN = 200 * 1000;
var
	n, m, i, a, b, c: int32;
	dsu, size: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function find(v: int32): int32;
begin
	if dsu[dsu[v]] <> dsu[v] then dsu[v] := find(dsu[v]);
	find := dsu[v];
end;

procedure union2(u, v: int32);
begin
	dsu[v] := u;
	inc(size[u], size[v]);
	dec(c);
end;

procedure union1(u, v: int32);
begin
	u := find(u);
	v := find(v);
	if u = v then
	else if size[u] > size[v] then
		union2(u, v)
	else
		union2(v, u);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for a := 1 to n do begin
		dsu[a] := a;
		size[a] := 1;
	end;

	c := n;
	for i := 1 to m do begin
		readln(a, b);
		union1(a, b);
	end;

	writeln(max(0, m - n + c));
end.
