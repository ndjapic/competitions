program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 400 * 1000;
var
	q, n, m, i, j, k, l, r: int32;
	s, t: string;
	c: array [-1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(q);
	readln(s);
	readln(t);

	n := length(s);
	m := length(t);

	c[m-1] := 0;
	c[m-2] := 0;

	for i := m to n do begin
		c[i] := c[i-1];
		j := m;
		while (j > 0) and (s[i - (m-j)] = t[j]) do dec(j);
		if j = 0 then inc(c[i]);
	end;

	for k := 1 to q do begin
		readln(l, r);
		if c[l-1+m-1] < c[r] then
			writeln('Yes')
		else
			writeln('No');
	end;
end.
