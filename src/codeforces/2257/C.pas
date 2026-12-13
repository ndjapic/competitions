program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 100 * 1000;
var
	notc, tci, n, m, i, j, k, mn: int32;
	p, a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		for i := 2 to n do read(p[i]);
		readln;

		readln(m);

		mn := n;
		for j := 1 to m do begin
			read(a[j]);
			mn := min(mn, a[j]);
		end;
		readln;

		k := m-1;
		write(k);

		for j := 1 to m do
			if a[j] <> mn then write(' ', a[j]);
		writeln;

	end;
end.
