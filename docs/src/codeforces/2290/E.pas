program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	notc, tci, n, k, i: int32;
	s: int64;
	a, d: array [-NN .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, k);

		for i := 1 to n do begin
			read(a[i]);
			d[i] := 0;
		end;
		readln;

		s := 0;
		for i := n downto 1 do begin
			inc(a[i], d[i]);
			inc(s, a[i]);
			inc(d[i-1], a[i] + d[i]);
			dec(d[i-1-k], a[i]);
		end;

		if odd(s) then
			writeln('Alice')
		else
			writeln('Bob');

	end;
end.
