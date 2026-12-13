program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections,
	generics.defaults;
var
	notc, tci, n, m, i, j, x: int32;
	ans: boolean;
	a, b: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	a := tlist<int32>.create;
	b := tlist<int32>.create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, m);

		a.clear();
		for i := 0 to n-1 do begin
			read(x);
			a.add(x);
			a.exchange(i, random(i+1));
		end;
		readln;
		a.sort();

		b.clear();
		for j := 0 to m-1 do begin
			read(x);
			b.add(x);
			b.exchange(j, random(j+1));
		end;
		readln;
		b.sort();

		ans := n >= 2*m;

		i := -1;
		for j := 0 to m-1 do
			if ans then begin
				while (i+1 < n) and (a[i+1] < b[j]) do inc(i);
				ans := i >= j;
			end;

		i := n;
		for j := m-1 downto 0 do
			if ans then begin
				while (i-1 >= 0) and (a[i-1] > b[j]) do dec(i);
				ans := n-i >= m-j;
			end;

		if ans then
			writeln('YES')
		else
			writeln('NO');

	end;

	a.free;
	b.free;
end.
