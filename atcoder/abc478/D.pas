program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
type
	tquery = record
		l, r, x: int32;
	end;
var
	n, q, i, j, j0, j1, l, r, x: int32;
	sa, sb, nob: array [0 .. NN] of int32;
	queries: tlist<tquery>;
	elm: tquery;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref a, b: tqueries): int32;
begin
	result := comparevalue(a.x, b.x);
	if result = 0 then
		result := comparevalue(a.l, b.l);
	if result = 0 then
		result := comparevalue(b.r, a.r);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, q);

	queries := tlist<tquery>.create;
	for j := 0 to q-1 do begin
		readln(elm.l, elm.r, elm.x);
		queries.add(elm);
		queries.exchange(j, random(j+1));
	end;
	readln;
	queries.sort(tcomparer<tqueries>.construct(cmp));

	j := 0;
	for x := 1 to q do begin
		j0 := j;
		while (j < q) and (queries[j].x = x) do inc(j);
		j1 := j-1;


	end;

	queries.free;
end.
