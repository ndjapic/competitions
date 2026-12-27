program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections;
var
	notc, tci, n, i, j, ans: int32;
	x, y: char;
	down: boolean;
	s: string;
	ind: array ['a' .. 'z'] of tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	for x := 'a' to 'z' do ind[x] := tlist<int32>.create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);
		readln(s);

		for x := 'a' to 'z' do ind[x].clear;

		for i := 1 to n do ind[s[i]].add(i);

		ans := 0;
		for x := 'z' downto 'b' do begin
			y := pred(x);
			down := false;
			for i in ind[x] do begin
				j := n+1-i;
				if s[i] > s[j] then begin
					s[i] := y;
					ind[y].add(i);
					down := true;
				end;
			end;
			if down then inc(ans);
		end;

		writeln(ans);

	end;
	for x := 'a' to 'z' do ind[x].free;
end.
