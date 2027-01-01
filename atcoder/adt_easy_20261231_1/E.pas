program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 800 * 1000;
var
	n, i, k: int32;
	s: string;
	miss: array [0 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);

	miss[0] := 0;
	for i := 1 to n do begin
		miss[i] := miss[i-1];
		if s[i] = 'x' then inc(miss[i]);
	end;

	i := 1;
	for k := 1 to n do begin
		while (i < n) and (miss[i] < k) do inc(i);
		writeln(i);
	end;
end.
