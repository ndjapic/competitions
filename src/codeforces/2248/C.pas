program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
uses
	generics.collections,
	generics.defaults, math;
const
	NN = 200 * 1000;
var
	notc, tci, n, i, x, y: int32;
	ans: int64;
	a: array [1 .. 2 * NN] of int32;
	c: array [1 .. NN] of int8;
	ind: array [1 .. NN, 1 .. 2] of int32;
	d: array [1 .. NN] of int64;
	p: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int32): int32;
begin
	result := CompareValue(d[r], d[l]);
	if result = 0 then
		result := CompareValue(ind[l, 1], ind[r, 1]);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;
	p := tlist<int32>.create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		for x := 1 to n do c[x] := 0;

		for i := 1 to 2*n do begin
			read(x);
			a[i] := x;
			inc(c[x]);
			ind[x, c[x]] := i;
		end;
		readln;

		p.clear();
		for x := 1 to n do begin
			d[x] := ind[x, 2] - ind[x, 1] + 1;
			p.add(x);
			p.exchange(x-1, random(x));
		end;
		p.sort(tcomparer<int32>.construct(cmp));

		ans := 0;

		for x in p do
			if (ind[x, 1] > 0) and (ind[x, 2] > 0) then begin
				inc(ans, sqr(d[x]));
				for i := ind[x, 1] to ind[x, 2] do begin
					y := a[i];
					if ind[y, 1] = i then
						ind[y, 1] := 0
					else if ind[y, 2] = i then
						ind[y, 2] := 0;
				end;
			end;

		for x in p do
			if (ind[x, 1] > 0) or (ind[x, 2] > 0) then
				inc(ans, 1);

		writeln(ans);

	end;
	p.free;
end.
