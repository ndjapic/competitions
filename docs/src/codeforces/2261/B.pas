program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200 * 1000;
var
	notc, tci, n, i, mx, mn, p2: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		mx := 0;
		mn := high(int32);

		for i := 1 to n do begin
			read(a[i]);
			mx := max(mx, a[i]);
			mn := min(mn, a[i]);
		end;
		readln;

		if mn = mx then
			writeln(mx)
		else begin

			p2 := 1 shl 29;
			while p2 > mx do p2 := p2 div 2;

			i := 1;
			while (i <= n) and (a[i] >= p2) do inc(i);

			if i <= n then
				writeln(2*p2-1)
			else begin

				while (p2 > 0) and (mx and p2 = mn and p2) do p2 := p2 div 2;
				if p2 > 0 then mx := mx or (2*p2-1);
				writeln(mx);

			end;

		end;

	end;
end.
