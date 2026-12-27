program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, generics.defaults, math;
const
	NN = 100;
var
	notc, tci, n, m, i, j: int32;
	ans: boolean;
	s: array [1 .. NN] of string;
	c: array [1 .. NN] of int32;
	p: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int32): int32;
begin
	Result := CompareValue(c[r], c[l]);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;
	p := tlist<int32>.create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, m);

		p.clear;
		for i := 1 to n do begin
			readln(s[i]);

			c[i] := 0;
			for j := 1 to m do
				if s[i][j] = '#' then inc(c[i]);

			p.add(i);
			p.exchange(i-1, random(i));
		end;
		p.sort(TComparer<int32>.Construct(cmp));

		ans := true;
		for i := 1 to n-1 do
			if ans then
				for j := 1 to m do
					ans := ans and ((s[p[i]][j] <> '#') or (s[p[i-1]][j] <> '.'));

		if ans then
			writeln('YES')
		else
			writeln('NO');

	end;
	p.free;
end.
