program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 20;
var
	notc, tci, n, k, i, ans: int32;
	c0: array [0 .. NN] of int32;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, k);
		readln(s);

		c0[0] := 0;
		ans := 0;
		for i := 1 to n do begin
			c0[i] := c0[i-1];
			if s[i] = '0' then inc(c0[i]);
			if (i mod k = 0) and (c0[i] = c0[i-k]) then inc(ans);
		end;

		writeln(ans);

	end;
end.
