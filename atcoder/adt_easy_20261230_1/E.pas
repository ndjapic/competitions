program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #WA
uses
	Generics.Collections, Generics.Defaults;
var
	ntc, tci, n, i, x, s1, sn, ans: int32;
	s: TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;
	s := TList<int32>.Create;

	readln(ntc);
	for tci := 1 to ntc do begin

		readln(n);

		s.Clear;
		read(s1);

		for i := 2 to n-1 do begin
			read(x);
			s.Add(x);
			s.Exchange(i-2, Random(i-1));
		end;

		readln(sn);
		s.Sort;

		ans := 2;
		i := 0;
		while (i < n-2) and (sn > 2 * s1) do
			if (s[i] <= s1) or (i+1 < n-2) and (s[i+1] > 2 * s1) then
				inc(i)
			else begin
				s1 := s[i];
				inc(ans);
			end;

		if sn > 2 * s1 then ans := -1;
		writeln(ans);

	end;
	s.Free;
end.
