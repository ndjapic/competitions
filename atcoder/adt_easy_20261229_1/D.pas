program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Math;
const
	NN = 100;
var
	m, d, i, ans: int32;
	s: string;
	watched: array [0 .. NN] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(m, d);
	readln(s);

	for i := 0 to m do watched[i] := 0;

	for i := 1 to m do
		if s[i] = 'G' then begin
			inc(watched[min(m, i+d)]);
			dec(watched[max(0, i-d-1)]);
		end;

	ans := 0;
	for i := m downto 1 do
		if watched[i] = 0 then
			inc(ans)
		else
			inc(watched[i-1], watched[i]);

	writeln(ans);
end.
