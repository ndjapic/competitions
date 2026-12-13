program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #custom #sort #WA
uses
	generics.collections, generics.defaults, math;
const
	MM = 100;
var
	n, m, i, j, k: int8;
	c1, c2: char;
	a: array [1 .. MM] of string;
	wins, ans: array [1 .. MM] of int8;
	p: tlist<int8>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int8): int32;
begin
	result := comparevalue(wins[r], wins[l]);
	if result = 0 then
		result := comparevalue(l, r);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	p := tlist<int8>.create;
	for i := 1 to 2*n do begin
		readln(a[i]);
		wins[i] := 0;
		ans[i] := i;
		p.add(i);
	end;

	for j := 1 to m do begin
		for k := 1 to n do begin
			c1 := a[ans[2 * k - 1], j];
			c2 := a[ans[2 * k], j];

			if (c2 = 'G') and (c1 = 'C') then
				inc(wins[2 * k])
			else if (c2 = 'C') and (c1 = 'P') then
				inc(wins[2 * k])
			else if (c2 = 'P') and (c1 = 'G') then
				inc(wins[2 * k])
			else if c1 <> c2 then
				inc(wins[2 * k - 1]);
		end;

		p.sort(tcomparer<int8>.construct(cmp));
		for i := 1 to 2*n do ans[i] := p[i-1];
	end;

	for i := 1 to 2*n do writeln(ans[i]);
end.
