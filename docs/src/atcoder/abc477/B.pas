program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, generics.defaults, math;
const
	NN = 100;
var
	n, i, j, k, o: int8;
	d: int32;
	x: array [1 .. NN] of int32;
	apart: array [1 .. NN] of boolean;
	ans: array [1 .. NN] of int8;
	p: tlist<int8>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int8): int32;
begin
	result := comparevalue(x[l], x[r]);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, d);

	p := tlist<int8>.create;
	for i := 1 to n do begin
		read(x[i]);
		p.add(i);
		p.exchange(i-1, random(i));
		apart[i] := true;
	end;
	readln;
	p.sort(tcomparer<int8>.construct(cmp));

	for o := 1 to n-1 do
		if x[p[o]] - x[p[o-1]] < d then begin
			apart[p[o]] := false;
			apart[p[o-1]] := false;
		end;

	k := 0;
	for i := 1 to n do
		if apart[i] then begin
			inc(k);
			ans[k] := i;
		end;

	writeln(k);
	if k > 0 then begin
		for j := 1 to k-1 do write(ans[j], ' ');
		writeln(ans[k]);
	end;

	p.free;
end.
