program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #default #sort #bisect
uses
	generics.collections,
	generics.defaults;
const
	NN = 200 * 1000;
var
	n, m, i, j, l, r, x: int32;
	s: array [1 .. NN] of int32;
	t: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, m);

	for i := 1 to n do read(s[i]);
	readln;

	t := tlist<int32>.create;
	for j := 1 to m do begin
		read(x);
		t.add(x);
		t.exchange(j-1, random(j));
	end;
	readln;
	t.sort;

	for i := 1 to n do begin
		l := -1;
		r := m;

		while r-l > 1 do begin
			j := (l+r) div 2;
			if t[j] <= s[i] then
				l := j
			else
				r := j;
		end;

		writeln(r);
	end;

	t.free;
end.
