program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	notc, tci, n, m, i, j: int32;
	loop, found: boolean;
	ch: char;
	w: string;
	a: array [1 .. NN] of string;
	c: array [0 .. NN] of array ['a' .. 'z'] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, m);

		for j := 0 to m do
			for ch := 'a' to 'z' do c[j][ch] := 0;

		for i := 1 to n do begin
			readln(w);
			c[0][w[1]] := 1;
		end;

		for j := 1 to m do begin
			readln(a[j]);
			a[j] := LowerCase(a[j]);
			for ch in a[j] do c[j][ch] := 1;
		end;

		loop := true;
		while loop and (m > 0) do begin

			j := 1;
			found := false;
			while (j <= m) and not found do begin
				ch := 'a';
				while (ch <= 'z') and (c[j][ch] <= c[0][ch]) do inc(ch);

				if ch > 'z' then
					found := true
				else
					inc(j);
			end;

			if found then begin
				inc(c[0][a[j][1]]);
				if j < m then begin
					a[j] := a[m];
					c[j] := c[m];
				end;
				dec(m);
			end else
				loop := false;

		end;

		if m = 0 then
			writeln('YES')
		else
			writeln('NO');

	end;
end.
