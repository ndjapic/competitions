program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
const
	NN = 200 * 1000;
var
	notc, tci, n, m, i: int32;
	s: string;
	a: array [1 .. NN] of char;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);
		readln(s);

		m := 0;
		for i := 1 to n do
			if (m > 0) and (s[i] = a[m]) then
				dec(m)
			else begin
				inc(m);
				a[m] := s[i];
			end;

		if odd(m) then
			writeln('NO')
		else
			writeln('YES');

	end;
end.
