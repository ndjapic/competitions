program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 1 shl 19;
var
	n, i, u, v: int32;
	ans: int8;
	s: array [1 .. NN] of int32;
	t: array [1 .. 2*NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 1 to n do begin
		read(s[i]);
		t[n-1+i] := i;
	end;
	readln;

	for v := n-1 downto 1 do
		if s[t[2*v]] > s[t[2*v+1]] then
			t[v] := t[2*v]
		else
			t[v] := t[2*v+1];

	for i := 1 to n do begin
		if i = t[1] then
			write(0)
		else begin
			ans := 1;
			v := n-1+i;
			u := v div 2;

			while t[u] = t[v] do begin
				inc(ans);
				v := u;
				u := v div 2;
			end;

			write(ans);
		end;

		if i < n then write(' ');
	end;
	writeln;
end.
