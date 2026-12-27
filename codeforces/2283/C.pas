program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	notc, tci, n, i, m, p2: int32;
	d: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		m := 0;
		for i := 1 to n do begin
			m := m xor i;
			d[i] := 0;
		end;

		p2 := 1;
		while 2*p2 <= n do inc(p2, p2);

		while p2 > 0 do begin
			if m and (2 * p2) = 0 then begin
				d[p2] := 1;
				m := m xor (3 * p2);
			end;
			p2 := p2 div 2;
		end;

		for i := 1 to n-1 do write(d[i], ' ');
		writeln(d[n]);

	end;
end.
